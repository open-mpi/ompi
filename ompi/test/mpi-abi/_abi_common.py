#
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

"""Foundational constants, result primitives, I/O, and shared
helpers for the MPI ABI test runner."""

import json
import os
import platform
import sys


CLASS_IMPLEMENTED = "implemented"
CLASS_NOT_IMPLEMENTED = "not_implemented"
CLASS_NOT_IN_STANDARD_ABI = "not_in_standard_abi"
CLASS_UNSUPPORTED_BY_BUILD = "unsupported_by_build"
CLASS_UNSUPPORTED_BY_OPEN_MPI = "unsupported_by_open_mpi"

TEST_NOT_WRITTEN = "test_not_written_yet"
TEST_NOT_APPLICABLE = "not_applicable"
TEST_CALLBACK_DEFERRED = "callback_deferred"

SKIP_STANDARD_ABI_DISABLED = "standard_abi_disabled"
SKIP_OPEN_MPI_TOOLS_UNAVAILABLE = "open_mpi_tools_unavailable"
FAIL_OPEN_MPI_ABI_CLASSIFICATION_UNCONFIRMED = (
    "open_mpi_abi_classification_unconfirmed"
)
SKIP_MPICH_TOOLS_UNAVAILABLE = "mpich_tools_unavailable"
SKIP_HEADER_UNAVAILABLE = "generated_standard_abi_header_unavailable"
SKIP_LINKAGE_INSPECTION_UNAVAILABLE = "linkage_inspection_unavailable"
SKIP_SYMBOL_DIAGNOSTICS_UNAVAILABLE = "symbol_diagnostics_unavailable"
# Plural: ALL Fortran bindings are disabled (e.g. a C probe that itself
# requires Fortran, or the whole-Fortran-off case).  Singular: exactly
# ONE binding layer (mpif.h / use mpi / use mpi_f08) is disabled.  The
# two are distinct skip reasons; do not interchange them.
SKIP_FORTRAN_BINDINGS_DISABLED = "fortran_bindings_disabled"
SKIP_FORTRAN_BINDING_DISABLED = "fortran_binding_disabled"
SKIP_FORTRAN_HELPERS_SHARED = "fortran_abi_helpers_shared_with_mpifh"
SKIP_FORTRAN_OPTIONAL_DATATYPES_DEFERRED = (
    "fortran_optional_datatypes_deferred"
)
SKIP_FORTRAN_WRAPPER_UNAVAILABLE = "fortran_wrapper_unavailable"
SKIP_RMA_SUPPORT_DISABLED = "rma_support_disabled"
SKIP_MPI_IO_SUPPORT_DISABLED = "mpi_io_support_disabled"
SKIP_DYNAMIC_PROCESS_DISABLED = "dynamic_process_disabled"
SKIP_DATAREP_UNSUPPORTED = "datarep_unsupported"

# MPICH does not implement user-defined datarep conversions at all: its
# MPI_Register_datarep() fails with
#
#   MPI_REGISTER_DATAREP(3042): Read and Write datarep conversions are
#   currently not supported by MPI-IO
#
# and it reports that as error class MPI_ERR_CONVERSION rather than as
# MPI_ERR_UNSUPPORTED_DATAREP / MPI_ERR_UNSUPPORTED_OPERATION, so the probe
# cannot recognize it as an "unsupported" skip and exits 2 instead of 77.
#
# This is not a cross-ABI problem: a program compiled with MPICH's own
# mpicc_abi and run under MPICH fails in exactly the same way.  Record it as
# an expected failure of the MPICH *runtime* so that it stays visible instead
# of masking a real regression.
XFAIL_MPICH_DATAREP_UNSUPPORTED = "mpich_datarep_conversions_unsupported"

# MPICH's MPI_T_pvar_start() and friends check that the handle is valid by
# dereferencing it before they check for MPI_T_PVAR_ALL_HANDLES.  With the
# standard ABI that constant is the integer 1, so MPICH crashes with SIGSEGV
# (pmodels/mpich#8274).  MPICH's mpiexec reports that as exit status 139 on
# Linux, but as 11 (the signal number) on macOS.  As above, MPICH fails the
# same way with its own mpicc_abi, so this is an expected failure of the
# MPICH runtime.
#
# MPICH fixed this on its main branch on 2026-12-12, in commit c50d7d5299
# (pmodels/mpich#8276).  The fix is likely to be in an MPICH release after
# 5.0.2; until then, every MPICH release has the crash.  Only the crash
# exit statuses are expected failures, so a fixed MPICH passes.
XFAIL_MPICH_PVAR_ALL_HANDLES = "mpich_pvar_all_handles_crash"
SKIP_MPIT_EVENTS_UNAVAILABLE = "mpit_events_unavailable"
SKIP_MPIT_EVENTS_REGISTRATION_ONLY = "mpit_events_registration_only"
SKIP_MPIT_EVENTS_DISABLED = "mpit_events_disabled"
SKIP_MPI_ABORT_TERMINATES_JOB = "mpi_abort_terminates_job"
SKIP_COMM_JOIN_REQUIRES_CONNECTED_FD = "comm_join_requires_connected_fd"
SKIP_PHASE10_CALLBACK_REQUIRED = "phase10_callback_required"
SKIP_CROSS_UNSUPPORTED_PLATFORM = "cross_unsupported_platform"
SKIP_MPICH_DIRECTIONS_INVALID = "mpich_directions_invalid"
SKIP_CROSS_PROBES_NOT_PASSED = "cross_probes_not_passed"
FAIL_CROSS_PROBES_NOT_EXECUTED = "cross_probes_not_executed"

# MPICH's MPI_T_pvar_get_info() checks pvar_index against the number of
# control variables rather than performance variables.  An index between
# the two is accepted, and MPICH then dereferences a NULL table entry and
# crashes with SIGSEGV (exit status 139 on Linux, 11 on macOS).  MPICH
# fails the same way with its own mpicc_abi, so this is an expected
# failure of the MPICH runtime.  That call is in a probe of its own, so
# that the expected failure covers no other crash.
#
# MPICH fixed this on its main branch on 2026-12-12, in commit 6bf55daad2
# (pmodels/mpich#8277).  The fix is likely to be in an MPICH release after
# 5.0.2; until then, every MPICH release has the crash.  Only the crash
# exit statuses are expected failures, so a fixed MPICH passes.
XFAIL_MPICH_PVAR_GET_INFO_INDEX = "mpich_pvar_get_info_index_crash"

# When an error handler that returns is invoked for an error raised without
# a handle (e.g. MPI_Win_fence on MPI_WIN_NULL), MPICH returns MPI_SUCCESS
# to the caller rather than the error code.  The handler itself sees the
# right communicator and error class.  MPICH behaves the same way with its
# own mpicc_abi, so this is an expected failure of the MPICH runtime.  The
# return value is checked under an exit code of its own, so the expected
# failure covers nothing else.
XFAIL_MPICH_NOHANDLE_ERROR_RETURN = "mpich_nohandle_error_returns_success"

EXPECTED_METADATA_VERSION = "5.0"
EXPECTED_API_COUNT = 567
EXPECTED_CONSTANT_COUNT = 373
DEFAULT_COMMAND_TIMEOUT = 30
MIN_EXPECTED_C_HEADER_PROTOTYPES = 1000

# Offset added to Open MPI internal handle indices to form standard ABI
# integer handle values.  Must match OMPI_ABI_HANDLE_BASE_OFFSET in
# ompi/mpi/c/abi_converters.h.
OMPI_ABI_HANDLE_BASE_OFFSET = 16385

MPI_REMOVED_LEGACY_C_NAMES = {
    "MPI_Attr_delete",
    "MPI_Attr_get",
    "MPI_Attr_put",
    "MPI_Keyval_create",
    "MPI_Keyval_free",
    "PMPI_Attr_delete",
    "PMPI_Attr_get",
    "PMPI_Attr_put",
    "PMPI_Keyval_create",
    "PMPI_Keyval_free",
}

MPI_REMOVED_LEGACY_CONSTANT_NAMES = {
    "MPI_DUP_FN",
    "MPI_NULL_COPY_FN",
    "MPI_NULL_DELETE_FN",
}

FORTRAN_BINDING_LANGUAGES = (
    "mpif.h",
    "use mpi",
    "use mpi_f08",
)

ANSI_RED = "\033[0;31m"
ANSI_GREEN = "\033[0;32m"
ANSI_BLUE = "\033[1;34m"
ANSI_YELLOW = "\033[0;33m"
ANSI_MAGENTA = "\033[0;35m"
ANSI_RESET = "\033[m"

VALID_CLASSIFICATIONS = {
    CLASS_IMPLEMENTED,
    CLASS_NOT_IMPLEMENTED,
    CLASS_NOT_IN_STANDARD_ABI,
    CLASS_UNSUPPORTED_BY_BUILD,
    CLASS_UNSUPPORTED_BY_OPEN_MPI,
}

VALID_TEST_STATUSES = {
    TEST_NOT_WRITTEN,
    TEST_NOT_APPLICABLE,
    TEST_CALLBACK_DEFERRED,
}

# Static metadata expectations.  These are intentionally hard gates.  The
# runner is generated against the current docs/ metadata shape, and a
# metadata version/count change means the MPI Forum ABI/API authority has
# changed underneath us.  Failing here is preferable to silently accepting
# a new standard constant or API without reviewing the generated probes,
# task list, skip policy, and completion gate.
ABI_CONVERTER_HANDLES = (
    ("Comm", "comm"),
    ("Errhandler", "errhandler"),
    ("File", "file"),
    ("Group", "group"),
    ("Info", "info"),
    ("Message", "message"),
    ("Op", "op"),
    ("Request", "request"),
    ("Session", "session"),
    ("Type", "type"),
    ("Win", "win"),
)

ABI_CONVERTER_KIND_BY_C_TYPE = {
    "MPI_Comm": "Comm",
    "MPI_Datatype": "Type",
    "MPI_Errhandler": "Errhandler",
    "MPI_File": "File",
    "MPI_Group": "Group",
    "MPI_Info": "Info",
    "MPI_Message": "Message",
    "MPI_Op": "Op",
    "MPI_Request": "Request",
    "MPI_Session": "Session",
    "MPI_Win": "Win",
}

ABI_CONVERTER_REQUIRED_KINDS = tuple(
    kind for kind, _stem in ABI_CONVERTER_HANDLES)

FORTRAN_ABI_HELPERS = (
    "abi_get_fortran_booleans",
    "abi_get_fortran_info",
    "abi_get_info",
    "abi_get_version",
    "abi_set_fortran_booleans",
    "abi_set_fortran_info",
)


def _read_json(path):
    with path.open("r", encoding="utf-8") as stream:
        return json.load(stream)


def _read_text(path):
    return path.read_text(encoding="utf-8", errors="ignore")


def _write_json(path, payload):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", encoding="utf-8") as stream:
        json.dump(payload, stream, indent=2, sort_keys=True)
        stream.write("\n")


def _write_text(path, text):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", encoding="utf-8") as stream:
        stream.write(text)


def _build_source_candidates(srcdir, builddir, relative_path):
    """Return build-tree/source-tree candidates for one repository path.

    VPATH builds keep generated files under the build tree while checked-in
    templates remain in the source tree.  Fast source-contract checks need to
    see both layouts: builddir first catches generated VPATH outputs, and
    srcdir preserves normal in-tree and dist-tarball behavior.
    """
    candidates = []
    for root in (builddir, srcdir):
        path = root / relative_path
        if path not in candidates:
            candidates.append(path)
    return candidates


def _first_existing_build_source_path(srcdir, builddir, relative_path):
    """Return the first existing build/source candidate for relative_path."""
    for path in _build_source_candidates(srcdir, builddir, relative_path):
        if path.exists():
            return path
    return None


def _missing_build_source_path(srcdir, builddir, relative_path):
    """Describe all searched candidates for a missing build/source path."""
    return " or ".join(
        str(path)
        for path in _build_source_candidates(srcdir, builddir, relative_path)
    )


def _probe_body_path(srcdir, case):
    """Return the checked-in C body snippet path for one probe case."""
    body_file = case.get("body_file")
    if body_file is None:
        return None
    return srcdir / "ompi" / "test" / "mpi-abi" / body_file


def _probe_body_text(srcdir, case):
    """Load the C body for one installed probe case.

    Long C snippets live in checked-in *.cbody.in files so the Python
    tables remain readable metadata contracts.  Keep a temporary inline
    fallback for older cases while preserving a one-body-source rule:
    exactly one of body or body_file may be present.
    """
    has_body = "body" in case
    has_body_file = "body_file" in case
    if has_body == has_body_file:
        raise RuntimeError(
            "probe {0} must define exactly one of body or body_file".
            format(case.get("name", "<unknown>")))
    if has_body:
        return case["body"]

    path = _probe_body_path(srcdir, case)
    if not path.exists():
        raise RuntimeError(
            "probe {0} body file is missing: {1}".format(
                case.get("name", "<unknown>"), path))
    return _read_text(path)


def _probe_prologue_text(srcdir, case):
    """Load optional top-level C helpers for one installed probe case.

    Most checked-in snippets are straight-line code inserted inside
    main().  Callback probes also need file-scope callback functions.
    Keeping those helpers in a separate prologue file preserves the
    body file as the readable description of the MPI runtime flow.
    """
    prologue_file = case.get("prologue_file")
    if prologue_file is None:
        return ""
    path = srcdir / "ompi" / "test" / "mpi-abi" / prologue_file
    if not path.exists():
        raise RuntimeError(
            "probe {0} prologue file is missing: {1}".format(
                case.get("name", "<unknown>"), path))
    return _read_text(path)


def _check_result(name, result, details=None, reason=None):
    """Create the normalized check result object used in reports."""
    return {
        "name": name,
        "result": result,
        "details": details or {},
        "skip_reason": reason,
    }


def _fail(name, message, **details):
    payload = {"message": message}
    payload.update(details)
    return _check_result(name, "FAIL", payload)


def _pass(name, **details):
    return _check_result(name, "PASS", details)


def _skip(name, reason, **details):
    return _check_result(name, "SKIP", details, reason)


def _xfail(name, reason, message, **details):
    """An *expected* failure: a known limitation of the peer MPI.

    Distinct from SKIP (the probe declined to run) and from FAIL (something
    is wrong with us).  An XFAIL says: the probe ran, it genuinely failed,
    and we know why -- the other implementation does not support what is
    being exercised.  It is reported separately so it stays visible rather
    than disappearing into the skip count, but it does not fail the suite.
    """
    payload = {"message": message}
    payload.update(details)
    return _check_result(name, "XFAIL", payload, reason)


def _count_by(entries, key):
    """Tally entries by the value of one key (a missing key counts as None)."""
    counts = {}
    for entry in entries:
        value = entry.get(key)
        counts[value] = counts.get(value, 0) + 1
    return counts


def _language_counts(entries):
    """Count manifest entries that expose each MPI language binding."""
    counts = {
        "c": 0,
        "mpif.h": 0,
        "use mpi": 0,
        "use mpi_f08": 0,
    }
    for entry in entries:
        for language, enabled in entry.get("languages", {}).items():
            if enabled:
                counts[language] += 1
    return counts


def _check_counts(checks):
    """Count PASS/SKIP/FAIL results across a list of check records."""
    return _count_by(checks, "result")


def _color_tests_enabled(setting):
    """Resolve Automake-compatible color-test settings."""
    if setting in ("yes", "always"):
        return True
    if setting in ("no", "never"):
        return False

    env_setting = os.environ.get("OMPI_ABI_TEST_COLOR_TESTS")
    if env_setting is None:
        env_setting = os.environ.get("AM_COLOR_TESTS")
    if env_setting is not None:
        env_setting = env_setting.strip().lower()
        if env_setting in ("yes", "always"):
            return True
        if env_setting in ("no", "never"):
            return False

    return os.environ.get("TERM") != "dumb" and sys.stdout.isatty()


class _Colors:
    """Apply Automake-style colors to progress lines when enabled."""

    def __init__(self, enabled):
        self.enabled = enabled

    def result(self, status, text):
        if not self.enabled:
            return text
        color = {
            "PASS": ANSI_GREEN,
            "SKIP": ANSI_BLUE,
            "XFAIL": ANSI_YELLOW,
            "FAIL": ANSI_RED,
            "ERROR": ANSI_MAGENTA,
        }.get(status)
        if color is None:
            return text
        return color + text + ANSI_RESET


class _Progress:
    """Emit make-check-style TEST/PASS/SKIP/FAIL progress lines."""

    # Cap each dumped stream so a pathological probe cannot flood the log.
    _MAX_STREAM_CHARS = 20000

    def __init__(self, enabled, colors, verbose=None):
        self.enabled = enabled
        self.colors = colors
        # Mirror Automake's "make check VERBOSE=1": when VERBOSE is set to a
        # non-empty value, dump each failing check's captured command and
        # output so CI logs are actionable instead of a bare "FAIL: <name>".
        if verbose is None:
            verbose = os.environ.get("VERBOSE", "")
        self.verbose = bool(verbose)

    def start(self, name):
        if self.enabled:
            print("TEST: {0}".format(name), flush=True)

    def check(self, check):
        if not self.enabled:
            return
        line = "{0}: {1}".format(check["result"], check["name"])
        if check["skip_reason"]:
            line += " ({0})".format(check["skip_reason"])
        print(self.colors.result(check["result"], line), flush=True)
        if self.verbose and check["result"] in ("FAIL", "ERROR"):
            self._emit_failure_detail(check.get("details") or {})

    def _emit_failure_detail(self, details):
        # Scalar diagnostics recorded directly on the check.
        for key in ("message", "reason", "implementation", "command",
                    "returncode", "error"):
            value = details.get(key)
            if value not in (None, ""):
                self._emit_block(key, value)
        # Every captured per-step JSON log ("log", "compile_log",
        # "linkage_log", "run_log", ...) holds the full command, cwd, exit
        # code, and stdout/stderr for that step -- dump them all.
        for key in sorted(details):
            if key == "log" or key.endswith("_log"):
                self._emit_probe_log(key, details[key])

    def _emit_probe_log(self, label, log_path):
        if not log_path:
            return
        try:
            with open(str(log_path)) as handle:
                data = json.load(handle)
        except (OSError, ValueError):
            return
        for key in ("command", "cwd", "returncode", "timed_out",
                    "stdout", "stderr"):
            value = data.get(key)
            if value in (None, "", False):
                continue
            self._emit_block("{0}.{1}".format(label, key), value)

    @classmethod
    def _emit_block(cls, label, value):
        text = value if isinstance(value, str) else repr(value)
        if len(text) > cls._MAX_STREAM_CHARS:
            text = ("...[truncated to last {0} chars]...\n".format(
                cls._MAX_STREAM_CHARS) + text[-cls._MAX_STREAM_CHARS:])
        print("    {0}:".format(label), flush=True)
        for out_line in text.rstrip("\n").splitlines() or [""]:
            print("      {0}".format(out_line), flush=True)


def _append_check(checks, check, progress):
    checks.append(check)
    if progress is not None:
        progress.check(check)


def _extend_checks(checks, new_checks, progress):
    checks.extend(new_checks)
    if progress is not None:
        for check in new_checks:
            progress.check(check)


def _env_positive_int(name, default):
    """Return a positive integer OMPI_ABI_TEST_* knob value, or the default.

    Operator-facing numeric knobs must not turn a typo (for example
    OMPI_ABI_TEST_TIMEOUT=30s, or an empty string) into an uncaught
    ValueError deep inside command execution that unwinds to main() and
    aborts the whole suite.  An unset, non-integer, or non-positive value
    falls back to the documented default so the run continues with a sane
    limit instead of a cryptic crash.
    """
    value = os.environ.get(name)
    if value is None:
        return default
    try:
        parsed = int(value.strip())
    except ValueError:
        return default
    if parsed <= 0:
        return default
    return parsed


def _runtime_loader_var():
    """Return the runtime library-path environment variable for the host.

    Windows (including Cygwin and MSYS) searches PATH for DLLs instead, and
    has no such variable.  Other POSIX systems use LD_LIBRARY_PATH.
    """
    system = platform.system()
    if system == "Darwin":
        return "DYLD_LIBRARY_PATH"
    if system == "Windows" or system.startswith(("CYGWIN", "MSYS", "MINGW")):
        return None
    return "LD_LIBRARY_PATH"


def _runtime_loader_env(library_path, loader_var, replace=False):
    """Return an environment with controlled runtime library lookup.

    Normal installed checks prepend an override so users can layer the
    ABI install over their shell environment.  MPICH compatibility runs
    need stricter behavior: when switching a binary between
    implementations, stale LD_LIBRARY_PATH/DYLD_LIBRARY_PATH entries can
    silently load the wrong libmpi.  The replace mode is therefore the
    policy 12B should use for cross-direction runtime jobs.
    """
    env = os.environ.copy()
    if not loader_var:
        return env
    if library_path:
        if replace:
            env[loader_var] = library_path
        else:
            existing = env.get(loader_var)
            env[loader_var] = (
                library_path if not existing
                else library_path + os.pathsep + existing
            )
    elif replace:
        env.pop(loader_var, None)
    return env


def _command_timeout():
    """Return the timeout used for compile, launcher, and inspection jobs.

    MPI launch failures often manifest as hangs rather than immediate
    errors, especially around two-rank barriers or mismatched launcher
    environments.  A timeout turns those hangs into ordinary FAIL records
    with command logs instead of wedging make check-abi indefinitely.
    """
    return _env_positive_int("OMPI_ABI_TEST_TIMEOUT", DEFAULT_COMMAND_TIMEOUT)
