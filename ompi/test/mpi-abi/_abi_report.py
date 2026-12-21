#
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

"""Result aggregation, human-readable summary, and JSON/text
output."""

import json
import os
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _abi_common import (
    FAIL_CROSS_PROBES_NOT_EXECUTED,
    FAIL_OPEN_MPI_ABI_CLASSIFICATION_UNCONFIRMED,
    SKIP_CROSS_UNSUPPORTED_PLATFORM, SKIP_MPICH_DIRECTIONS_INVALID,
    SKIP_MPICH_TOOLS_UNAVAILABLE, SKIP_OPEN_MPI_TOOLS_UNAVAILABLE,
    SKIP_STANDARD_ABI_DISABLED, _Colors, _append_check, _check_counts,
    _count_by, _fail, _language_counts, _write_json, _write_text)
from _abi_discovery import (
    _mpich_tools_available, _mpich_unavailable_details,
    _open_mpi_tool_override_requested,
    _open_mpi_tools_available, _open_mpi_tools_present)
from _abi_installed import (
    run_installed_checks)
from _abi_cross import (
    _symbol_diagnostics, _tool_info, run_cross_checks)
from _abi_fast import (
    run_fast_checks)


# Guidance shared by both the SKIP and FAIL paths of check-abi-mpich.  A
# single source per reason keeps the two paths from drifting when wording
# is fixed in one place but not the other.
_CROSS_MODE_GUIDANCE = {
    SKIP_MPICH_TOOLS_UNAVAILABLE: (
        "No usable MPICH MPI Forum ABI tools were found.  Build MPICH "
        "with MPI Forum ABI support, ensure mpicc_abi, mpi_abi.h, "
        "and libmpi_abi are installed, put MPICH on PATH, or set "
        "MPICH_ABI_TEST_MPICC and "
        "MPICH_ABI_TEST_MPIRUN.  See ompi/test/mpi-abi/README.md for "
        "check-abi-mpich setup."
    ),
    SKIP_OPEN_MPI_TOOLS_UNAVAILABLE: (
        "Open MPI ABI tools were not found.  Install Open MPI with "
        "standard ABI support, put its tools on PATH, or set "
        "OMPI_ABI_TEST_MPICC_ABI and OMPI_ABI_TEST_MPIRUN.  See "
        "ompi/test/mpi-abi/README.md for check-abi-mpich setup."
    ),
    SKIP_CROSS_UNSUPPORTED_PLATFORM: (
        "This platform does not expose a supported runtime library "
        "path environment variable for MPICH compatibility tests.  "
        "See ompi/test/mpi-abi/README.md for check-abi-mpich setup."
    ),
    SKIP_MPICH_DIRECTIONS_INVALID: (
        "OMPI_ABI_TEST_MPICH_DIRECTIONS contains an invalid value.  "
        "Use both, mpich-to-ompi, ompi-to-mpich, "
        "mpich_compile_open_mpi_run, or "
        "open_mpi_compile_mpich_run."
    ),
}

# Guidance that only applies when the reason is a hard mode-level FAIL.
_CROSS_MODE_FAILURE_ONLY_GUIDANCE = {
    SKIP_STANDARD_ABI_DISABLED: (
        "Open MPI was configured without standard ABI support.  "
        "Reconfigure and install Open MPI with standard ABI support "
        "before running make check-abi-mpich."
    ),
    FAIL_OPEN_MPI_ABI_CLASSIFICATION_UNCONFIRMED: (
        "Open MPI ABI tools were found but could not be validated "
        "as an Open MPI MPI Forum ABI installation.  Check the "
        "reported discovery evidence, wrapper link flags, standard "
        "ABI header path, and OMPI_ABI_TEST_* overrides."
    ),
    FAIL_CROSS_PROBES_NOT_EXECUTED: (
        "No MPICH compatibility cross probes executed successfully.  "
        "Inspect the per-probe SKIP reasons and command logs under "
        "the ABI test output directory."
    ),
}


def _mode_skip_guidance(mode, skip_reason):
    """Return user-facing guidance for mode-level SKIP results."""
    if mode != "check-abi-mpich":
        return None
    return _CROSS_MODE_GUIDANCE.get(skip_reason)


def _mode_failure_guidance(mode, failure_reason):
    """Return user-facing guidance for mode-level FAIL results."""
    if mode != "check-abi-mpich":
        return None
    if failure_reason in _CROSS_MODE_FAILURE_ONLY_GUIDANCE:
        return _CROSS_MODE_FAILURE_ONLY_GUIDANCE[failure_reason]
    return _CROSS_MODE_GUIDANCE.get(failure_reason)


def _append_mode_failure(checks, progress, name, reason, message,
                         specifics=(), **details):
    """Append a FAIL check for an explicit mode prerequisite failure.

    specifics are sentences describing what went wrong in this
    particular run; they are appended to the general guidance.
    """
    guidance = _mode_failure_guidance("check-abi-mpich", reason)
    if specifics:
        guidance = "  ".join(
            ([guidance] if guidance else []) + list(specifics))
    if guidance is not None:
        details["guidance"] = guidance
    _append_check(checks, _fail(name, message, reason=reason, **details),
                  progress)
    return guidance


def build_report(manifest, mode, srcdir, builddir, outdir, progress=None):
    """Run the requested mode and assemble the machine-readable report.

    Mode-level SKIPs are decided before running subordinate checks so a
    build without standard ABI support remains a spec-sanctioned skip
    rather than failing completion gates or installed-tool discovery.
    """
    api_entries = manifest["apis"]
    constant_entries = manifest["constants"]
    standard_abi = manifest["configuration"]["standard_abi"]
    classifications = _count_by(api_entries, "classification")
    test_status = _count_by(api_entries, "test_status")
    constant_classifications = _count_by(constant_entries, "classification")
    constant_test_status = _count_by(constant_entries, "test_status")

    skip_reason = None
    failure_guidance = None
    result = "PASS"
    tools = _tool_info(mode)
    fast_checks = []
    installed_checks = []
    cross_checks = []
    cross_environment = None

    if mode in ("coverage", "check-fast", "check-abi"):
        if standard_abi["enabled"] is False:
            result = "SKIP"
            skip_reason = SKIP_STANDARD_ABI_DISABLED

    if result != "SKIP" and mode in ("coverage", "check-fast"):
        fast_checks = run_fast_checks(manifest, srcdir, builddir, progress)
        if any(check["result"] == "FAIL" for check in fast_checks):
            result = "FAIL"

    if result != "SKIP" and mode == "check-abi":
        if not _open_mpi_tools_available(tools):
            if (_open_mpi_tool_override_requested() or
                    _open_mpi_tools_present(tools)):
                result = "FAIL"
                reason = FAIL_OPEN_MPI_ABI_CLASSIFICATION_UNCONFIRMED
                message = (
                    "Open MPI ABI tools were found but could not be "
                    "validated for ABI testing"
                )
                if _open_mpi_tool_override_requested():
                    message = "explicit Open MPI ABI tool override is invalid"
                _append_check(installed_checks, _fail(
                    "installed_open_mpi_prerequisites",
                    message,
                    reason=reason,
                    open_mpi_tools=tools["open_mpi"],
                    discovery=tools.get("discovery", {})), progress)
            else:
                result = "SKIP"
                skip_reason = SKIP_OPEN_MPI_TOOLS_UNAVAILABLE
        else:
            installed_checks = run_installed_checks(
                manifest, mode, srcdir, outdir, tools, progress)
            if any(check["result"] == "FAIL"
                   for check in installed_checks):
                result = "FAIL"

    if mode == "check-abi-mpich":
        if standard_abi["enabled"] is False:
            result = "FAIL"
            failure_guidance = _append_mode_failure(
                cross_checks,
                progress,
                "mpich_prerequisites",
                SKIP_STANDARD_ABI_DISABLED,
                "standard ABI support is required for check-abi-mpich",
                standard_abi=standard_abi)
        elif tools["cross"]["direction_error"]:
            result = "FAIL"
            failure_guidance = _append_mode_failure(
                cross_checks,
                progress,
                "mpich_prerequisites",
                SKIP_MPICH_DIRECTIONS_INVALID,
                "invalid OMPI_ABI_TEST_MPICH_DIRECTIONS value",
                raw_value=tools["cross"]["direction_raw_value"],
                invalid_values=tools["cross"]["direction_invalid_values"])
        elif tools["cross"]["runtime_loader"] is None:
            result = "FAIL"
            failure_guidance = _append_mode_failure(
                cross_checks,
                progress,
                "mpich_prerequisites",
                SKIP_CROSS_UNSUPPORTED_PLATFORM,
                "unsupported platform for MPICH compatibility tests",
                platform=tools["cross"]["platform"])
        elif not _open_mpi_tools_available(tools):
            result = "FAIL"
            reason = SKIP_OPEN_MPI_TOOLS_UNAVAILABLE
            message = "Open MPI ABI tools are required for check-abi-mpich"
            if _open_mpi_tools_present(tools):
                reason = FAIL_OPEN_MPI_ABI_CLASSIFICATION_UNCONFIRMED
                message = (
                    "Open MPI ABI tools were found but could not be "
                    "validated for check-abi-mpich"
                )
            failure_guidance = _append_mode_failure(
                cross_checks,
                progress,
                "mpich_prerequisites",
                reason,
                message,
                open_mpi_tools=tools["open_mpi"],
                discovery=tools.get("discovery", {}))
        elif not _mpich_tools_available(tools):
            result = "FAIL"
            failure_guidance = _append_mode_failure(
                cross_checks,
                progress,
                "mpich_prerequisites",
                SKIP_MPICH_TOOLS_UNAVAILABLE,
                "MPICH MPI Forum ABI tools are required for "
                "check-abi-mpich",
                specifics=_mpich_unavailable_details(tools),
                mpich_tools=tools["mpich"],
                discovery=tools.get("discovery", {}))
        else:
            cross_checks, cross_environment = run_cross_checks(
                manifest, srcdir, tools, outdir, progress)
            if any(check["result"] == "FAIL" for check in cross_checks):
                result = "FAIL"
            else:
                cross_summary = next(
                    (check for check in cross_checks
                     if check["name"] == "cross_direction_summary"),
                    None)
                if (cross_summary is not None and
                        cross_summary["result"] == "SKIP"):
                    result = "FAIL"
                    failure_guidance = _append_mode_failure(
                        cross_checks,
                        progress,
                        "mpich_cross_probes_executed",
                        FAIL_CROSS_PROBES_NOT_EXECUTED,
                        "no MPICH compatibility cross probes executed "
                        "successfully",
                        cross_direction_summary=cross_summary)

    return {
        "mode": mode,
        "result": result,
        "skip_reason": skip_reason,
        "skip_guidance": _mode_skip_guidance(mode, skip_reason),
        "failure_guidance": failure_guidance,
        "srcdir": str(srcdir),
        "builddir": str(builddir),
        "tmpdir": os.environ.get("OMPI_ABI_TEST_TMPDIR")
                  or tempfile.gettempdir(),
        "tools": tools,
        "symbol_diagnostics": _symbol_diagnostics(),
        "fast_checks": fast_checks,
        "installed_checks": installed_checks,
        "cross_checks": cross_checks,
        "cross_environment": cross_environment,
        "summary": {
            "apis_total": len(api_entries),
            "api_classifications": classifications,
            "api_test_status": test_status,
            "constants_total": len(constant_entries),
            "constant_classifications": constant_classifications,
            "constant_test_status": constant_test_status,
            "fast_check_status": _check_counts(fast_checks),
            "installed_check_status": _check_counts(installed_checks),
            "cross_check_status": _check_counts(cross_checks),
            "language_coverage": _language_counts(api_entries),
        },
    }


def _append_check_section(lines, colors, title, checks, verbose):
    """Append a titled block of per-check result lines to the summary.

    Each mode populates only some of the fast/installed/cross sections
    (e.g., check-abi never runs cross checks), so an empty section is
    shown as "none" only in verbose output.
    """
    if not checks and not verbose:
        return
    lines.append(title)
    if checks:
        for check in checks:
            line = "  {0}: {1}".format(check["name"], check["result"])
            if check["skip_reason"]:
                line += " ({0})".format(check["skip_reason"])
            lines.append(colors.result(check["result"], line))
    else:
        lines.append("  none")
    lines.append("")


# Result categories always shown in the totals block, in display order.
# Any other result value that appears (e.g., ERROR) is appended after them.
_TOTALS_RESULTS = ("PASS", "SKIP", "XFAIL", "FAIL")


def _result_totals(report):
    """Return (total, [(result, count), ...]) across every check section."""
    checks = (report["fast_checks"] + report["installed_checks"] +
              report["cross_checks"])
    counts = _check_counts(checks)
    ordered = [(result, counts.get(result, 0)) for result in _TOTALS_RESULTS]
    ordered.extend(sorted(
        (str(result), count) for result, count in counts.items()
        if result not in _TOTALS_RESULTS))
    return len(checks), ordered


def _append_result_totals(lines, colors, report):
    """Append an Automake-style "# TOTAL / # PASS / ..." block."""
    total, ordered = _result_totals(report)
    width = max(len(result) for result, _ in ordered + [("TOTAL", 0)])
    lines.append("Test results:")
    lines.append("# {0:<{1}} {2}".format("TOTAL:", width + 1, total))
    for result, count in ordered:
        line = "# {0:<{1}} {2}".format(result + ":", width + 1, count)
        # Like Automake, only color a non-zero count so a clean run's
        # zero FAIL line does not show up in red.
        lines.append(colors.result(result, line) if count else line)
    lines.append("")


def _summary_text(report, colors=None, verbose=True):
    """Render a human-readable summary from a report object.

    The tool-discovery and symbol-diagnostics JSON dumps (and empty check
    sections) are emitted only when verbose is true.  The abi-summary.txt
    file is always rendered verbosely; the console copy honors VERBOSE.
    """
    if colors is None:
        colors = _Colors(False)
    lines = []
    lines.append("MPI ABI test summary")
    lines.append("====================")
    lines.append("mode: {0}".format(report["mode"]))
    result_text = "result: {0}".format(report["result"])
    lines.append(colors.result(report["result"], result_text))
    if report["skip_reason"]:
        lines.append("skip_reason: {0}".format(report["skip_reason"]))
    if report.get("skip_guidance"):
        lines.append("skip_guidance: {0}".format(report["skip_guidance"]))
    if report.get("failure_guidance"):
        lines.append("failure_guidance: {0}".format(
            report["failure_guidance"]))
    if report.get("completion_gate") is not None:
        gate = report["completion_gate"]
        lines.append("completion_gate: {0}".format(gate["result"]))
        if gate.get("skip_preserved"):
            lines.append("completion_gate_skip_preserved: true")
        if gate["findings"]:
            lines.append("completion_gate_findings:")
            for finding in gate["findings"][:20]:
                lines.append("  {0}: {1}".format(
                    finding["kind"], finding["message"]))
    lines.append("srcdir: {0}".format(report["srcdir"]))
    lines.append("builddir: {0}".format(report["builddir"]))
    lines.append("tmpdir: {0}".format(report["tmpdir"]))
    lines.append("")
    lines.append("API entries: {0}".format(report["summary"]["apis_total"]))
    for key, value in sorted(report["summary"]["api_classifications"].items()):
        lines.append("  {0}: {1}".format(key, value))
    lines.append("")
    lines.append("API test status:")
    for key, value in sorted(report["summary"]["api_test_status"].items()):
        lines.append("  {0}: {1}".format(key, value))
    lines.append("")
    lines.append("ABI constants: {0}".format(
        report["summary"]["constants_total"]))
    for key, value in sorted(
            report["summary"]["constant_classifications"].items()):
        lines.append("  {0}: {1}".format(key, value))
    lines.append("")
    lines.append("ABI constant test status:")
    for key, value in sorted(
            report["summary"]["constant_test_status"].items()):
        lines.append("  {0}: {1}".format(key, value))
    lines.append("")
    _append_check_section(lines, colors, "Fast checks:",
                          report["fast_checks"], verbose)
    _append_check_section(lines, colors, "Installed checks:",
                          report["installed_checks"], verbose)
    _append_check_section(lines, colors, "Cross checks:",
                          report["cross_checks"], verbose)
    if report.get("cross_environment") is not None:
        env = report["cross_environment"]
        lines.append("Cross environment:")
        lines.append("  platform: {0}".format(env["platform"]))
        lines.append("  runtime_loader: {0}".format(env["runtime_loader"]))
        lines.append("  directions: {0}".format(
            ", ".join(env["directions"]) if env["directions"] else "none"))
        for name, tool in sorted(env["tools"].items()):
            version = tool.get("probes", {}).get("version", {})
            version_line = version.get("stdout_first_line") or \
                version.get("stderr_first_line") or "unavailable"
            lines.append("  {0}: {1}".format(name, tool["path"]))
            lines.append("    version: {0}".format(version_line))
        lines.append("")
    lines.append("Language coverage:")
    for key, value in sorted(report["summary"]["language_coverage"].items()):
        lines.append("  {0}: {1}".format(key, value))
    lines.append("")
    if verbose:
        lines.append("Tools:")
        lines.append(json.dumps(report["tools"], indent=2, sort_keys=True))
        lines.append("")
        lines.append("Symbol diagnostics:")
        lines.append(json.dumps(
            report["symbol_diagnostics"], indent=2, sort_keys=True))
        lines.append("")
    else:
        lines.append("Tool discovery and symbol diagnostics omitted from "
                     "console output;")
        lines.append("see abi-summary.txt / abi-report.json, or re-run "
                     "with VERBOSE=1.")
        lines.append("")
    _append_result_totals(lines, colors, report)
    return "\n".join(lines)


def write_outputs(manifest, report, outdir):
    """Write manifest, JSON report, and plain-text summary files."""
    outdir.mkdir(parents=True, exist_ok=True)
    manifest_path = outdir / "abi-manifest.json"
    report_path = outdir / "abi-report.json"
    summary_path = outdir / "abi-summary.txt"
    _write_json(manifest_path, manifest)
    _write_json(report_path, report)
    _write_text(summary_path, _summary_text(report))
    return manifest_path, report_path, summary_path
