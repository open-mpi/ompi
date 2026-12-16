#!/usr/bin/env python3
#
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

"""Unit tests for the pure helpers of the MPI ABI test runner.

These exercise the self-contained parsing, evaluation, classification,
and selection helpers that gate the whole ABI suite's correctness but do
not require an installed MPI, a launcher, or a compiler.  They run under
`make check` (wired into check-local) so a regression in any of these
functions is caught in CI.  Keep this module Python 3.7 compatible.
"""

import ast
import contextlib
import os
import re
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _abi_common import (
    _check_counts, _count_by, _env_positive_int, _language_counts,
    _runtime_loader_var)
from _abi_cross import _cross_direction_selection, _cross_direction_summary
from _abi_discovery import (
    _env_bool, _mpich_candidate, _mpich_report_candidates,
    _mpich_unavailable_details, _quick_command_output)
from _abi_fast import _probe_case_files_check
from _abi_manifest import (
    _api_family, _detect_optional_features, _extra_abi_sources,
    _feature_requirement,
    _has_large_count_variant, _is_collective_op, _large_count_entry,
    _rank_requirement)
from _abi_probes import (
    _callback_api_coverage_audit, _eval_integer_expression_node,
    _extract_integer_constant, _normalize_c_signature_text,
    _optional_feature_skip_reason, _parse_c_header_prototypes,
    _parse_header_constant_names, _parse_header_constants)
from _abi_installed import (
    _abi_library_basename_matches,
    _abi_library_preference_key,
    _cross_wrapper_intent_check,
    _darwin_otool_install_name,
    _defined_nm_symbols,
    _expected_abi_typedef_names,
    _host_ipv4_interfaces,
    _linux_library_line,
    _linux_resolved_library,
    _non_mpi_exports,
    _open_mpi_library_stem,
    _parse_c_header_typedef_names,
    _parse_c_signature,
    _parse_direct_dependencies,
    _wrapper_selects_abi_header,
)
from _abi_report import _result_totals, _summary_text
from _abi_tables import (
    INSTALLED_C_ABI_PROBES,
    INSTALLED_FORTRAN_COMPILE_PROBES,
    INSTALLED_FORTRAN_RUNTIME_PROBES,
    LEGACY_ATTRIBUTE_API_NAMES,
)


# Shared library file name suffixes in the styles that installations
# use.  Nothing may depend on a particular library version, so the tests
# of library names run over all of them.
ELF_LIBRARY_SUFFIXES = (".so", ".so.1", ".so.1.0.0", ".so.40", ".so.0.0.0",
                        ".so.custom")
DARWIN_LIBRARY_SUFFIXES = (".dylib", ".1.dylib", ".1.0.0.dylib",
                           ".40.dylib", ".custom.dylib")
LIBRARY_SUFFIXES = ELF_LIBRARY_SUFFIXES + DARWIN_LIBRARY_SUFFIXES


@contextlib.contextmanager
def _environ(name, value):
    """Temporarily set (or unset, if value is None) one environment var."""
    sentinel = object()
    previous = os.environ.get(name, sentinel)
    if value is None:
        os.environ.pop(name, None)
    else:
        os.environ[name] = value
    try:
        yield
    finally:
        if previous is sentinel:
            os.environ.pop(name, None)
        else:
            os.environ[name] = previous


@contextlib.contextmanager
def _header_file(text):
    """Write header text to a temporary file and yield its Path."""
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "mpi.h"
        path.write_text(text, encoding="utf-8")
        yield path


class IntegerConstantTests(unittest.TestCase):
    def test_literals_and_expressions(self):
        cases = {
            "0": 0,
            "42": 42,
            "0x2A": 42,
            "0xFFu": 255,
            "1 << 8": 256,
            "(1 << 4)": 16,
            "0xff & 0x0f": 15,
            "1 | 4 | 16": 21,
            "3 + 4 * 2": 11,
            "-1": -1,
            "~0": -1,
            # Cast forms as they appear in the generated ABI header:
            # an outer-parenthesized ((Type) value) handle constant.
            "((int)0x10)": 16,
            "((MPI_Comm) 0x54000000)": 0x54000000,
        }
        for expr, expected in cases.items():
            with self.subTest(expr=expr):
                self.assertEqual(_extract_integer_constant(expr), expected)

    def test_identifier_bearing_expressions_reject(self):
        # Anything that would need a preprocessor model must return None
        # rather than pulling one integer token out of the wrong place.
        for expr in ("MPI_VERSION", "MPI_COMM_WORLD", "SOME_MACRO + 1",
                     "0x1p4", "1 / 0 is not parsed"):
            with self.subTest(expr=expr):
                self.assertIsNone(_extract_integer_constant(expr))

    def test_eval_node_directly(self):
        tree = ast.parse("(2 << 3) | 1", mode="eval")
        self.assertEqual(_eval_integer_expression_node(tree), 17)
        # A bare identifier node evaluates to None (unresolved).
        name_tree = ast.parse("FOO", mode="eval")
        self.assertIsNone(_eval_integer_expression_node(name_tree))


class HeaderConstantParsingTests(unittest.TestCase):
    HEADER = """\
#define MPI_TAG_UB 100
#define MPI_UNDEFINED (-1)
#define MPI_ALIAS MPI_TAG_UB
#define MPI_NOT_NUMERIC some_runtime_symbol
enum {
    MPI_IDENT = 0,
    MPI_CONGRUENT,
    MPI_SIMILAR,
    MPI_UNEQUAL = 5
};
"""

    def test_parse_header_constants_values(self):
        with _header_file(self.HEADER) as path:
            constants, unparsed = _parse_header_constants(path)
        self.assertEqual(constants["MPI_TAG_UB"], 100)
        self.assertEqual(constants["MPI_UNDEFINED"], -1)
        # Alias resolves to its target's value.
        self.assertEqual(constants["MPI_ALIAS"], 100)
        # Implicit enum continuation.
        self.assertEqual(constants["MPI_IDENT"], 0)
        self.assertEqual(constants["MPI_CONGRUENT"], 1)
        self.assertEqual(constants["MPI_SIMILAR"], 2)
        self.assertEqual(constants["MPI_UNEQUAL"], 5)
        # A non-numeric, non-alias #define is tracked as unparsed.
        self.assertIn("MPI_NOT_NUMERIC", unparsed)

    def test_parse_header_constant_names(self):
        with _header_file(self.HEADER) as path:
            names = _parse_header_constant_names(path)
        for expected in ("MPI_TAG_UB", "MPI_UNDEFINED", "MPI_ALIAS",
                         "MPI_IDENT", "MPI_CONGRUENT", "MPI_SIMILAR",
                         "MPI_UNEQUAL"):
            self.assertIn(expected, names)

    def test_constant_name_cache_is_isolated(self):
        # The memoized parser must not leak a mutable set between callers.
        with _header_file(self.HEADER) as path:
            first = _parse_header_constant_names(path)
            first.add("BOGUS")
            second = _parse_header_constant_names(path)
        self.assertNotIn("BOGUS", second)


class PrototypeParsingTests(unittest.TestCase):
    HEADER = """\
typedef int MPI_Fint;
int MPI_Send(const void *buf, int count);
OMPI_DECLSPEC int MPI_Recv(void *buf, int count);
extern int PMPI_Send(const void *buf, int count);
int MPI_Init(int *argc, char ***argv);
"""

    def test_prototypes_extracted(self):
        with _header_file(self.HEADER) as path:
            prototypes = _parse_c_header_prototypes(path)
        self.assertEqual(
            set(prototypes),
            {"MPI_Send", "MPI_Recv", "PMPI_Send", "MPI_Init"})
        self.assertEqual(prototypes["MPI_Send"]["return_type"], "int")
        # The typedef line must not be picked up as a prototype.
        self.assertNotIn("MPI_Fint", prototypes)

    def test_prototype_cache_is_isolated(self):
        # The memoized parser must not let a caller poison the cache by
        # mutating the returned map or its per-name entries.
        with _header_file(self.HEADER) as path:
            first = _parse_c_header_prototypes(path)
            first["MPI_Send"]["return_type"] = "MUTATED"
            first["BOGUS"] = {}
            second = _parse_c_header_prototypes(path)
        self.assertEqual(second["MPI_Send"]["return_type"], "int")
        self.assertNotIn("BOGUS", second)


class SignatureNormalizationTests(unittest.TestCase):
    def test_whitespace_collapse(self):
        self.assertEqual(
            _normalize_c_signature_text("int   MPI_Foo(void)"),
            "int MPI_Foo(void)")

    def test_argv_and_pointer_spacing(self):
        normalized = _normalize_c_signature_text(
            "int MPI_Init(int *argc, char argv[])")
        self.assertIn("char* argv[]", normalized)
        self.assertIn("int* argc", normalized)

    def test_idempotent(self):
        text = "int  MPI_Send ( const void * buf , int count ) ;"
        once = _normalize_c_signature_text(text)
        twice = _normalize_c_signature_text(once)
        self.assertEqual(once, twice)


class ApiFamilyTests(unittest.TestCase):
    def test_collective_variants(self):
        for name in ("MPI_Allreduce", "MPI_Iallreduce", "MPI_Ibarrier",
                     "MPI_Iscatterv", "MPI_Scatter", "MPI_Scatterv",
                     "MPI_Alltoallw", "MPI_Barrier_init"):
            with self.subTest(name=name):
                self.assertEqual(_api_family(name), "collective")
                self.assertEqual(
                    _rank_requirement(_api_family(name)), 2)

    def test_neighbor_is_not_collective(self):
        # Neighborhood collectives keep their own topology family.
        self.assertEqual(_api_family("MPI_Neighbor_allgather"), "neighbor")
        self.assertFalse(_is_collective_op("neighbor"))

    def test_other_families(self):
        self.assertEqual(_api_family("MPI_Comm_rank"), "comm")
        self.assertEqual(_api_family("MPI_Send"), "point_to_point")
        self.assertEqual(_api_family("MPI_Win_create"), "win")


class FeatureRequirementTests(unittest.TestCase):
    def test_canonical_feature_keys(self):
        # Keys must match _detect_optional_features()/skip-reason map.
        self.assertEqual(_feature_requirement("mpi_t"), "mpit_events")
        self.assertEqual(_feature_requirement("file"), "mpi_io")
        self.assertEqual(_feature_requirement("rma"), "rma")
        self.assertEqual(_feature_requirement("win"), "rma")
        # Sessions are always built, so the family is not gated.
        self.assertIsNone(_feature_requirement("session"))
        self.assertIsNone(_feature_requirement("comm"))

    def test_feature_keys_are_recognized(self):
        # Guard against drift between the keys _feature_requirement()
        # produces and the keys the detector/skip-reason maps recognize:
        # a literal-value test alone would not have caught the "mpi_t"
        # no-op gate that round 2 fixed.
        valid = set(_detect_optional_features(Path(".")))
        for family in ("mpi_t", "file", "rma", "win", "session", "comm"):
            key = _feature_requirement(family)
            if key is None:
                continue
            self.assertIn(key, valid)
            self.assertNotEqual(
                _optional_feature_skip_reason(key),
                "optional_feature_disabled")


class ResultAggregationTests(unittest.TestCase):
    def test_count_by_missing_key_bucket(self):
        entries = [{"result": "PASS"}, {"result": "PASS"},
                   {"result": "FAIL"}, {}]
        counts = _count_by(entries, "result")
        self.assertEqual(counts["PASS"], 2)
        self.assertEqual(counts["FAIL"], 1)
        # An entry missing the key tallies under the None bucket.
        self.assertEqual(counts[None], 1)

    def test_check_counts(self):
        checks = [{"result": "PASS"}, {"result": "SKIP"}, {"result": "PASS"}]
        self.assertEqual(_check_counts(checks), {"PASS": 2, "SKIP": 1})

    def test_language_counts(self):
        entries = [
            {"languages": {"c": True, "mpif.h": False,
                           "use mpi": True, "use mpi_f08": False}},
            {"languages": {"c": True, "mpif.h": True,
                           "use mpi": False, "use mpi_f08": False}},
        ]
        counts = _language_counts(entries)
        self.assertEqual(counts["c"], 2)
        self.assertEqual(counts["mpif.h"], 1)
        self.assertEqual(counts["use mpi"], 1)
        self.assertEqual(counts["use mpi_f08"], 0)


def _summary_report(fast=(), installed=(), cross=()):
    """Return a minimal report object accepted by _summary_text()."""
    def checks(results):
        return [{"name": "check_{0}".format(index), "result": result,
                 "skip_reason": None}
                for index, result in enumerate(results)]
    return {
        "mode": "check-abi",
        "result": "PASS",
        "skip_reason": None,
        "srcdir": "/src",
        "builddir": "/build",
        "tmpdir": "/tmp",
        "tools": {"tools_marker": True},
        "symbol_diagnostics": {"symbol_marker": True},
        "fast_checks": checks(fast),
        "installed_checks": checks(installed),
        "cross_checks": checks(cross),
        "cross_environment": None,
        "summary": {
            "apis_total": 0,
            "api_classifications": {},
            "api_test_status": {},
            "constants_total": 0,
            "constant_classifications": {},
            "constant_test_status": {},
            "language_coverage": {},
        },
    }


class SummaryTextTests(unittest.TestCase):
    def test_result_totals_span_all_sections(self):
        report = _summary_report(fast=["PASS"],
                                 installed=["PASS", "SKIP", "FAIL"],
                                 cross=["XFAIL", "ERROR"])
        total, ordered = _result_totals(report)
        self.assertEqual(total, 6)
        # The fixed categories always appear, in order, even when zero;
        # anything else is appended after them.
        self.assertEqual(ordered, [("PASS", 2), ("SKIP", 1), ("XFAIL", 1),
                                   ("FAIL", 1), ("ERROR", 1)])

    def test_result_totals_empty(self):
        total, ordered = _result_totals(_summary_report())
        self.assertEqual(total, 0)
        self.assertEqual(ordered, [("PASS", 0), ("SKIP", 0), ("XFAIL", 0),
                                   ("FAIL", 0)])

    def test_verbose_gates_json_dumps_and_empty_sections(self):
        report = _summary_report(installed=["PASS", "SKIP"])
        quiet = _summary_text(report, verbose=False)
        self.assertNotIn("tools_marker", quiet)
        self.assertNotIn("symbol_marker", quiet)
        self.assertNotIn("Fast checks:", quiet)
        self.assertNotIn("Cross checks:", quiet)
        self.assertIn("Installed checks:", quiet)
        self.assertIn("VERBOSE=1", quiet)
        self.assertIn("# TOTAL: 2", quiet)

        loud = _summary_text(report, verbose=True)
        self.assertIn("tools_marker", loud)
        self.assertIn("symbol_marker", loud)
        self.assertIn("Fast checks:\n  none", loud)
        self.assertIn("Cross checks:\n  none", loud)
        self.assertIn("# TOTAL: 2", loud)


class CallbackCoverageAuditTests(unittest.TestCase):
    def _legacy_name(self):
        return sorted(LEGACY_ATTRIBUTE_API_NAMES)[0]

    def test_uncovered_legacy_name_counted_once(self):
        # A single authority records an implemented/declared/uncovered/
        # untolerated legacy attribute API exactly once.
        legacy = self._legacy_name()
        manifest = {"apis": [
            {"name": legacy, "classification": "implemented",
             "languages": {"c": True}, "callback": True},
        ]}
        header = "int {0}(void);\n".format(legacy)
        with _header_file(header) as path:
            result = _callback_api_coverage_audit(
                manifest, path, [], tolerated_legacy_names=set())
        counts = result["details"]["missing_by_package_counts"]
        self.assertEqual(
            counts.get("chunk10a_legacy_attribute_callbacks"), 1)

    def test_covered_legacy_name_not_flagged_missing(self):
        # A legacy name a callback probe covers must not be flagged as
        # missing (the double-count fix's second failure mode).
        legacy = self._legacy_name()
        manifest = {"apis": [
            {"name": legacy, "classification": "implemented",
             "languages": {"c": True}, "callback": True},
        ]}
        header = "int {0}(void);\n".format(legacy)
        cases = [{"name": "probe", "api_names": [legacy]}]
        with _header_file(header) as path:
            result = _callback_api_coverage_audit(
                manifest, path, cases, tolerated_legacy_names=set())
        counts = result["details"]["missing_by_package_counts"]
        self.assertNotIn("chunk10a_legacy_attribute_callbacks", counts)
        self.assertEqual(result["details"]["covered"], 1)


class EnvKnobTests(unittest.TestCase):
    def test_env_positive_int(self):
        with _environ("OMPI_ABI_TEST_TIMEOUT", None):
            self.assertEqual(_env_positive_int("OMPI_ABI_TEST_TIMEOUT", 30), 30)
        for raw, expected in (("45", 45), ("30s", 30), ("", 30),
                              ("-5", 30), ("0", 30), ("  12 ", 12)):
            with self.subTest(raw=raw):
                with _environ("OMPI_ABI_TEST_TIMEOUT", raw):
                    self.assertEqual(
                        _env_positive_int("OMPI_ABI_TEST_TIMEOUT", 30),
                        expected)

    def test_env_bool_tristate(self):
        with _environ("OMPI_ABI_TEST_KNOB", None):
            self.assertIsNone(_env_bool("OMPI_ABI_TEST_KNOB"))
        for raw in ("1", "true", "YES", "On"):
            with self.subTest(raw=raw):
                with _environ("OMPI_ABI_TEST_KNOB", raw):
                    self.assertTrue(_env_bool("OMPI_ABI_TEST_KNOB"))
        for raw in ("0", "false", "no", "OFF", ""):
            with self.subTest(raw=raw):
                with _environ("OMPI_ABI_TEST_KNOB", raw):
                    self.assertFalse(_env_bool("OMPI_ABI_TEST_KNOB"))

    def test_env_bool_rejects_typo(self):
        # A typo must be a loud error, not a silent False that disables
        # ABI testing.
        with _environ("OMPI_ABI_TEST_KNOB", "ture"):
            with self.assertRaises(RuntimeError):
                _env_bool("OMPI_ABI_TEST_KNOB")


class RuntimeLoaderVarTests(unittest.TestCase):
    def test_platforms(self):
        for system, expected in (
                ("Linux", "LD_LIBRARY_PATH"),
                ("FreeBSD", "LD_LIBRARY_PATH"),
                ("SunOS", "LD_LIBRARY_PATH"),
                ("Darwin", "DYLD_LIBRARY_PATH"),
                ("Windows", None),
                ("CYGWIN_NT-10.0-19045", None),
                ("MSYS_NT-10.0-19045", None)):
            with self.subTest(system=system), \
                    mock.patch("_abi_common.platform.system",
                               return_value=system):
                self.assertEqual(_runtime_loader_var(), expected)


class DiscoveryCommandTests(unittest.TestCase):
    """Discovery must identify each tool using that tool's own libraries."""

    def setUp(self):
        self.loader_var = _runtime_loader_var()
        if self.loader_var is None:
            self.skipTest("no runtime loader variable on this platform")
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.prefix = Path(tmp.name) / "mpich"
        for name in ("lib", "custom"):
            (self.prefix / name).mkdir(parents=True)
        self.tool = self.prefix / "bin" / "mpichversion"

    def search_path(self, inherited, library_dirs=()):
        """Return the library search path that the tool would run with.

        Do not run a real program: whether it could start with a modified
        library search path, and whether it would see it, depends on the
        host.
        """
        with _environ(self.loader_var, inherited), \
                mock.patch("_abi_discovery.subprocess.run") as run:
            run.return_value = subprocess.CompletedProcess(
                [], 0, stdout="output", stderr="")
            self.assertEqual(
                _quick_command_output([str(self.tool)], library_dirs),
                "output")
        self.assertEqual(run.call_count, 1)
        return run.call_args[1]["env"][self.loader_var].split(os.pathsep)

    def test_own_library_dir_precedes_inherited_path(self):
        self.assertEqual(self.search_path("/opt/openmpi/lib"),
                         [str(self.prefix / "lib"), "/opt/openmpi/lib"])

    def test_inherited_path_unset(self):
        self.assertEqual(self.search_path(None), [str(self.prefix / "lib")])

    def test_wrapper_library_dirs_come_first(self):
        custom = str(self.prefix / "custom")
        self.assertEqual(
            self.search_path("/opt/openmpi/lib", [custom, "/does/not/exist"]),
            [custom, str(self.prefix / "lib"), "/opt/openmpi/lib"])


class MpichUnavailableDetailsTests(unittest.TestCase):
    """The report must say why MPICH was not selected."""

    def details(self, candidates=(), mpicc=None, mpirun=None,
                include_path=None, library_path=None):
        tools = {"discovery": {"mpich": list(candidates)}}
        with _environ("MPICH_ABI_TEST_MPICC", mpicc), \
                _environ("MPICH_ABI_TEST_MPIRUN", mpirun), \
                _environ("MPICH_ABI_TEST_INCLUDE_PATH", include_path), \
                _environ("MPICH_ABI_TEST_LIBRARY_PATH", library_path), \
                _environ("PATH", os.pathsep.join(["/opt/a/bin", "/opt/b/bin"])):
            return " ".join(_mpich_unavailable_details(tools))

    def test_nothing_found_lists_searched_directories(self):
        self.assertIn("in: /opt/a/bin, /opt/b/bin.", self.details())

    def test_bad_override_is_named(self):
        text = self.details(mpicc="/does/not/exist/mpicc_abi")
        self.assertIn("MPICH_ABI_TEST_MPICC is set to "
                      "/does/not/exist/mpicc_abi, which is not", text)
        # PATH is not searched when the compiler is overridden
        self.assertNotIn("Searched", text)

    def test_mpirun_override_is_named(self):
        # An MPIRUN override restricts discovery to its own directory
        text = self.details(mpirun=sys.executable)
        self.assertIn("MPICH_ABI_TEST_MPIRUN is set to " + sys.executable,
                      text)
        self.assertIn("in that same directory", text)
        self.assertNotIn("Searched", text)

    def test_rejected_candidate_gives_reasons(self):
        text = self.details([{
            "tools": {"mpicc": "/opt/mpich/bin/mpicc_abi", "mpirun": None},
            "evidence": {
                "unsuitable_reasons": ["candidate_identified_as_open_mpi"]},
        }])
        self.assertIn("Rejected /opt/mpich/bin/mpicc_abi: "
                      "candidate_identified_as_open_mpi, missing_mpirun.",
                      text)
        self.assertNotIn("Searched", text)

    def test_path_overrides_are_named(self):
        directory = os.path.dirname(os.path.abspath(__file__))
        text = self.details(include_path="/does/not/exist",
                            library_path=directory)
        self.assertIn("MPICH_ABI_TEST_INCLUDE_PATH is set to "
                      "/does/not/exist, which is not a directory.", text)
        self.assertIn("MPICH_ABI_TEST_LIBRARY_PATH is set to " + directory +
                      ".", text)
        # They do not affect which directories are searched for MPICH
        self.assertIn("Searched", text)

    def test_conflicting_evidence_is_still_reported(self):
        candidate = {
            "candidate_kind": "mpich", "implementation": "unknown",
            "valid": False, "tools": {"mpicc": "/opt/mpich/bin/mpicc_abi"},
            "evidence": {"has_own_mpich_header": True},
        }
        self.assertEqual(
            _mpich_report_candidates([candidate], include_invalid=True),
            [candidate])

    def test_include_override_does_not_make_open_mpi_look_like_mpich(self):
        # Both candidates identify themselves as Open MPI.  Only the one that
        # has its own MPICH header is worth reporting as a rejected MPICH.
        with tempfile.TemporaryDirectory() as tmp:
            candidates = []
            for name, macro in (("mpich", "MPICH_VERSION"),
                                ("openmpi", "OMPI_MPI_H")):
                prefix = Path(tmp) / name
                for directory in ("bin", "include"):
                    (prefix / directory).mkdir(parents=True)
                (prefix / "include" / "mpi.h").write_text(
                    "#define {0}\n".format(macro), encoding="utf-8")
                wrapper = prefix / "bin" / "mpicc_abi"
                wrapper.write_text("", encoding="utf-8")
                wrapper.chmod(0o755)
                with mock.patch("_abi_discovery._quick_command_output",
                                return_value="Open MPI"):
                    candidates.append(_mpich_candidate(
                        str(wrapper),
                        include_override=str(Path(tmp) / "mpich" / "include")))
            self.assertEqual(
                _mpich_report_candidates(candidates, include_invalid=True),
                candidates[:1])


class CrossDirectionSelectionTests(unittest.TestCase):
    def test_default_both(self):
        result = _cross_direction_selection("both")
        self.assertEqual(
            result["directions"],
            ["mpich_compile_open_mpi_run", "open_mpi_compile_mpich_run"])
        self.assertFalse(result["error"])

    def test_aliases(self):
        self.assertEqual(
            _cross_direction_selection("mpich-to-ompi")["directions"],
            ["mpich_compile_open_mpi_run"])
        self.assertEqual(
            _cross_direction_selection("ompi-to-mpich")["directions"],
            ["open_mpi_compile_mpich_run"])

    def test_typo_is_error(self):
        result = _cross_direction_selection("bogus")
        self.assertTrue(result["error"])
        self.assertEqual(result["invalid_values"], ["bogus"])
        self.assertEqual(result["directions"], [])

    def test_empty_is_error(self):
        result = _cross_direction_selection("")
        self.assertTrue(result["error"])
        self.assertIn("<empty>", result["invalid_values"])

    def test_partial_valid_and_dedup(self):
        result = _cross_direction_selection("mpich-to-ompi,typo")
        self.assertEqual(result["directions"], ["mpich_compile_open_mpi_run"])
        self.assertEqual(result["invalid_values"], ["typo"])
        deduped = _cross_direction_selection("both,mpich-to-ompi")
        self.assertEqual(len(deduped["directions"]), 2)


class CrossDirectionSummaryTests(unittest.TestCase):
    def _tools(self):
        return {
            "open_mpi": {"mpicc_abi": "/omp/mpicc_abi",
                         "mpirun": "/omp/mpirun"},
            "mpich": {"mpicc": "/mpich/mpicc", "mpirun": "/mpich/mpirun"},
            "cross": {
                "runtime_loader": "LD_LIBRARY_PATH",
                "directions": ["mpich_compile_open_mpi_run",
                               "open_mpi_compile_mpich_run"],
                "open_mpi_paths": {"library": "/omp/lib",
                                   "launcher_args": None},
                "mpich_paths": {"library": "/mpich/lib",
                                "launcher_args": "-x"},
            },
        }

    def test_roles_by_direction(self):
        summary = _cross_direction_summary(self._tools())

        forward = summary["mpich_compile_open_mpi_run"]
        self.assertEqual(forward["compile_implementation"], "mpich")
        self.assertEqual(forward["compile_wrapper"], "/mpich/mpicc")
        self.assertEqual(forward["run_implementation"], "open_mpi")
        self.assertEqual(forward["launcher"], "/omp/mpirun")
        self.assertEqual(forward["runtime_library_path"], "/omp/lib")
        self.assertIsNone(forward["launcher_args"])

        reverse = summary["open_mpi_compile_mpich_run"]
        self.assertEqual(reverse["compile_implementation"], "open_mpi")
        self.assertEqual(reverse["compile_wrapper"], "/omp/mpicc_abi")
        self.assertEqual(reverse["run_implementation"], "mpich")
        self.assertEqual(reverse["launcher"], "/mpich/mpirun")
        self.assertEqual(reverse["runtime_library_path"], "/mpich/lib")
        self.assertEqual(reverse["launcher_args"], "-x")



class LargeCountManifestTests(unittest.TestCase):
    """Which APIs get a "_c" manifest entry, and what it holds."""

    @staticmethod
    def _api(kinds=(), return_kind="ERROR_CODE", **attributes):
        attrs = {"c_expressible": True}
        attrs.update(attributes)
        return {"attributes": attrs, "return_kind": return_kind,
                "parameters": [{"kind": kind} for kind in kinds]}

    def test_has_large_count_variant(self):
        for api, expected in (
                (self._api(("BUFFER", "POLYXFER_NUM_ELEM")), True),
                (self._api((), return_kind="POLYFUNCTION"), True),
                (self._api(("BUFFER", "RANK")), False),
                (self._api(("POLYXFER_NUM_ELEM",), c_expressible=False),
                 False),
                (self._api(("POLYXFER_NUM_ELEM",), callback=True), False),
                (self._api(("POLYXFER_NUM_ELEM",),
                           predefined_function=True), False)):
            self.assertEqual(_has_large_count_variant(api), expected, api)

    def test_large_count_entry(self):
        base = {"key": "mpi_send", "name": "MPI_Send", "stem": "send",
                "large_count_base": None, "classification": "implemented",
                "languages": {"c": True, "mpif.h": True, "use mpi": True,
                              "use mpi_f08": True}}
        entry = _large_count_entry(base)
        self.assertEqual((entry["key"], entry["name"], entry["stem"]),
                         ("mpi_send_c", "MPI_Send_c", "send_c"))
        self.assertEqual(entry["large_count_base"], "MPI_Send")
        self.assertEqual(entry["classification"], "implemented")
        self.assertEqual([lang for lang, used in entry["languages"].items()
                          if used], ["c"])
        self.assertTrue(base["languages"]["mpif.h"])


class ExtraAbiSourcesTests(unittest.TestCase):
    """Parsing of extra_abi_fns in Makefile_abi.include."""

    def _sources(self, text):
        with tempfile.TemporaryDirectory() as tmp:
            if text is not None:
                with open(os.path.join(tmp, "Makefile_abi.include"),
                          "w") as makefile:
                    makefile.write(text)
            return _extra_abi_sources(Path(tmp))

    def test_multiple_lines(self):
        self.assertEqual(
            self._sources("other = no.c\nextra_abi_fns = \\\n"
                          "\tpcontrol.c \\\n\tabi_foo.c\n\nmore = no2.c\n"),
            {"pcontrol.c", "abi_foo.c"})

    def test_missing_is_error(self):
        for text in (None, "other = no.c\n"):
            with self.assertRaises(RuntimeError):
                self._sources(text)


class ProbeCaseFilesTests(unittest.TestCase):
    """Each way in which tables, case files, and Makefile.am disagree."""

    def _check(self, on_disk, listed, referenced):
        with tempfile.TemporaryDirectory() as tmp:
            test_dir = Path(tmp) / "ompi" / "test" / "mpi-abi"
            (test_dir / "cases" / "c-abi").mkdir(parents=True)
            for name in on_disk:
                (test_dir / name).write_text("")
            (test_dir / "Makefile.am").write_text(
                "CASES = \\\n" + " \\\n".join(
                    "\t" + name for name in listed) + "\n")
            table = [{"name": name, "body_file": name}
                     for name in referenced]
            return _probe_case_files_check(tmp, tables=(table,))

    def test_agreement_ignores_stray_files(self):
        case = "cases/c-abi/a.cbody.in"
        result = self._check([case, case + "~", "cases/.DS_Store"],
                             [case], [case])
        self.assertEqual(result["result"], "PASS", result)

    def test_disagreements(self):
        case, other = "cases/c-abi/a.cbody.in", "cases/c-abi/b.cbody.in"
        both = [case, other]
        for on_disk, listed, referenced, problems in (
                ([case], [case], both,
                 {"referenced_but_missing",
                  "referenced_but_not_in_makefile"}),
                (both, [case], both,
                 {"referenced_but_not_in_makefile",
                  "on_disk_but_not_in_makefile"}),
                ([case], both, [case], {"in_makefile_but_missing"}),
                (both, both, [case], {"on_disk_but_unused"})):
            result = self._check(on_disk, listed, referenced)
            self.assertEqual(result["result"], "FAIL", result)
            self.assertEqual(
                {key for key in result["details"]
                 if key.startswith(("referenced_", "on_disk_",
                                    "in_makefile_"))}, problems, result)


class InstalledParserTests(unittest.TestCase):
    """Canned-fixture checks for the pure parsers in _abi_installed."""

    def test_defined_nm_symbols(self):
        output = "\n".join([
            "0000000000001000 T _MPI_Send",
            "0000000000002000 D MPI_COMM_WORLD_STORAGE",
            "                 U MPI_Recv",
            "0000000000003000 w _weak_undefined",
            "0000000000004000 W MPI_Weak_defined",
            "not-a-symbol-line",
        ])
        symbols = _defined_nm_symbols(output)
        self.assertIn("MPI_Send", symbols)
        self.assertIn("MPI_COMM_WORLD_STORAGE", symbols)
        self.assertIn("MPI_Weak_defined", symbols)
        self.assertNotIn("MPI_Recv", symbols)
        self.assertNotIn("weak_undefined", symbols)

    def test_defined_nm_symbols_other_lines(self):
        output = "\n".join([
            "libmpi_abi.dylib (for architecture arm64):",
            "nm: warning: lib.so: unsupported GNU_PROPERTY_TYPE (5) "
            "type: 0xc0010002",
            "0000000000001000 T _init",
            "0000000000002000 T MPI_Send",
        ])
        self.assertEqual(_defined_nm_symbols(output), {"init", "MPI_Send"})
        self.assertEqual(_defined_nm_symbols(output, strip_underscore=False),
                         {"_init", "MPI_Send"})

    def test_darwin_otool_install_name(self):
        for suffix in DARWIN_LIBRARY_SUFFIXES:
            library = "/opt/open mpi/lib/libmpi_abi" + suffix
            line = ("\t" + library + " (compatibility version 1.0.0, "
                    "current version 1.0.0)")
            self.assertEqual(_darwin_otool_install_name(line), library)
        self.assertEqual(_darwin_otool_install_name("  /plain/path.dylib  "),
                         "/plain/path.dylib")

    def test_parse_direct_dependencies(self):
        for suffix in DARWIN_LIBRARY_SUFFIXES:
            library = "/run/My MPI/lib/libmpi_abi" + suffix
            otool = "\n".join([
                "/run/My MPI/probe:",
                "\t" + library + " (compatibility version 1.0.0, "
                "current version 1.0.0)",
                "\t/usr/lib/libSystem.B.dylib (compatibility version 1.0.0, "
                "current version 1351.0.0)",
                "",
            ])
            self.assertEqual(_parse_direct_dependencies(otool, True),
                             [library, "/usr/lib/libSystem.B.dylib"])
        for suffix in ELF_LIBRARY_SUFFIXES:
            library = "libmpi_abi" + suffix
            readelf = "\n".join([
                " 0x0000000000000001 (NEEDED)             "
                "Shared library: [" + library + "]",
                " 0x0000000000000001 (NEEDED)             "
                "Shared library: [libc.so.6]",
                " 0x000000000000000c (INIT)               0x1000",
            ])
            self.assertEqual(_parse_direct_dependencies(readelf, False),
                             [library, "libc.so.6"])
            # The elftoolchain readelf of FreeBSD has no parentheses.
            elftoolchain = readelf.replace("(", "").replace(")", "")
            self.assertEqual(_parse_direct_dependencies(elftoolchain, False),
                             [library, "libc.so.6"])

    def test_open_mpi_library_stem(self):
        for suffix in LIBRARY_SUFFIXES:
            for directory in ("", "/run/My MPI/lib/", "@rpath/"):
                for stem in ("mpi_abi", "mpi", "open_mpi", "open-pal",
                             "pmix", "ompi-prrte", "event_extra",
                             "mca_common_ompio"):
                    name = directory + "lib" + stem + suffix
                    self.assertEqual(_open_mpi_library_stem(name), stem,
                                     name)
                # A version in the name itself, as libevent has.
                name = directory + "libevent_core-2.1" + suffix
                self.assertEqual(_open_mpi_library_stem(name), "event_core",
                                 name)
                # System and other libraries, wherever they are, are not
                # Open MPI's.
                for other in ("libc", "libm", "libSystem.B", "libmpich",
                              "libmpi_abi_extra", "libgfortran"):
                    name = directory + other + suffix
                    self.assertIsNone(_open_mpi_library_stem(name), name)
        for name in ("ld-linux-x86-64.so.2", "libmpi_abi.a",
                     "libmpi_abi.txt", "mpi_abi.so"):
            self.assertIsNone(_open_mpi_library_stem(name), name)

    def test_non_mpi_exports(self):
        symbols = {"MPI_Send", "PMPI_Send", "MPIX_Query_cuda_support",
                   "PMPIX_Query_cuda_support", "_init", "_fini",
                   "__bss_start", "_edata", "_end", "_DYNAMIC",
                   "_GLOBAL_OFFSET_TABLE_", "init", "end",
                   "ompi_convert_abi_obj_handle_intern_obj_handle",
                   "mpi_send_", "opal_output"}
        self.assertEqual(
            _non_mpi_exports(symbols),
            ["end", "init", "mpi_send_",
             "ompi_convert_abi_obj_handle_intern_obj_handle",
             "opal_output"])

    def test_linux_library_line_and_resolution(self):
        for suffix in ELF_LIBRARY_SUFFIXES:
            library = "libmpi_abi" + suffix
            output = "\n".join([
                "\tlinux-vdso.so.1 (0x0000ffff8dfcd000)",
                "\t" + library + " => /opt/ompi/lib/" + library +
                " (0x0000ffff8dc00000)",
                "\tlibmissing.so => not found",
            ])
            self.assertEqual(
                _linux_resolved_library(output, "libmpi_abi.so"),
                "/opt/ompi/lib/" + library)
            self.assertIsNone(
                _linux_resolved_library(output, "libmissing.so"))
            self.assertIsNone(_linux_resolved_library(output, "libabsent.so"))
            self.assertIsNotNone(_linux_library_line(output, "libmissing.so"))

    def test_abi_library_basename_matches(self):
        for basename in ("libmpi_abi" + suffix
                         for suffix in LIBRARY_SUFFIXES):
            self.assertTrue(
                _abi_library_basename_matches(basename, "mpi_abi"),
                basename)
        self.assertTrue(
            _abi_library_basename_matches("libmpi_abi.a", "mpi_abi"))
        self.assertFalse(
            _abi_library_basename_matches("libmpi_abi.a", "mpi_abi",
                                          include_static=False))
        for basename in ("libmpi.so", "libmpi_abi.txt", "mpi_abi.so"):
            self.assertFalse(
                _abi_library_basename_matches(basename, "mpi_abi"),
                basename)

    def test_abi_library_preference_key_orders_dynamic_first(self):
        for darwin in DARWIN_LIBRARY_SUFFIXES:
            for elf in ELF_LIBRARY_SUFFIXES:
                names = ["libmpi_abi.a", "libmpi_abi" + elf,
                         "libmpi_abi" + darwin]
                ordered = sorted((Path(name) for name in names),
                                 key=_abi_library_preference_key)
                self.assertEqual([p.name for p in ordered],
                                 [names[2], names[1], names[0]])

    def test_parse_c_signature(self):
        parsed = _parse_c_signature(
            "int  MPI_Send(const void *buf, int count, MPI_Datatype "
            "datatype, int dest, int tag, MPI_Comm comm)")
        self.assertEqual(parsed["name"], "MPI_Send")
        self.assertEqual(parsed["return_type"], "int")
        self.assertTrue(parsed["args"].startswith("const void* buf"))
        parsed = _parse_c_signature("double PMPI_Wtime(void)")
        self.assertEqual(parsed["name"], "PMPI_Wtime")
        self.assertIsNone(_parse_c_signature("not a signature"))

    def test_parse_c_header_typedef_names(self):
        with _header_file("""
typedef struct MPI_ABI_Comm *MPI_Comm;
typedef int (MPI_Comm_copy_attr_function)(MPI_Comm, int, void *,
                                          void *, void *, int *);
typedef struct {
    int MPI_SOURCE;
} MPI_Status;
typedef int not_an_mpi_name;
""") as header:
            names = _parse_c_header_typedef_names(header)
        self.assertIn("MPI_Comm", names)
        self.assertIn("MPI_Comm_copy_attr_function", names)
        self.assertIn("MPI_Status", names)
        self.assertNotIn("not_an_mpi_name", names)

    def test_expected_abi_typedefs_skip_deprecated(self):
        manifest = {"constants": [
            {"name": "MPI_COMM_WORLD", "c_type": "MPI_Comm",
             "category": "RESERVED_COMMUNICATORS"},
            {"name": "MPI_COMM_DUP_FN",
             "c_type": "MPI_Comm_copy_attr_function *",
             "category": "FUNCTIONS"},
            {"name": "MPI_DUP_FN", "c_type": "MPI_Copy_function *",
             "category": "DEPRECATED_FUNCS"},
            {"name": "MPI_NULL_DELETE_FN", "c_type": "MPI_Delete_function *",
             "category": "DEPRECATED_FUNCS"},
            {"name": "MPI_TAG_UB", "c_type": "int", "category": "KEYS"},
            {"name": "MPI_NO_C_TYPE", "c_type": None, "category": "KEYS"},
        ]}
        self.assertEqual(_expected_abi_typedef_names(manifest), {
            "MPI_Aint", "MPI_Count", "MPI_Offset", "MPI_Comm",
            "MPI_Comm_copy_attr_function"})


class WrapperIntentTests(unittest.TestCase):
    def test_wrapper_selects_abi_header(self):
        root = "/opt/ompi/include"
        header = Path(root) / "standard_abi" / "mpi.h"
        cases = (
            # The ABI header's directory is directly on the include path
            (["-I" + root + "/standard_abi"], True),
            # MPI_ABI makes the normal mpi.h include the ABI header
            (["-DMPI_ABI", "-I" + root], True),
            # Without MPI_ABI, the normal mpi.h is Open MPI's own ABI
            (["-I" + root], False),
            (["-DMPI_ABI"], False),
            (["-DMPI_ABI", "-I/opt/other/include"], False),
        )
        for words, expected in cases:
            with self.subTest(words=words):
                self.assertEqual(
                    _wrapper_selects_abi_header(words, header), expected)

    def test_macro_does_not_excuse_other_layouts(self):
        # Only the standard_abi subdirectory is reached through MPI_ABI.
        header = Path("/opt/mpich/include/mpi_abi.h")
        self.assertFalse(_wrapper_selects_abi_header(
            ["-DMPI_ABI", "-I/opt/mpich"], header))
        self.assertTrue(_wrapper_selects_abi_header(
            ["-DMPI_ABI", "-I/opt/mpich/include"], header))

    def test_default_include_dir_needs_no_flag(self):
        # Open MPI's wrappers omit -I/usr/include
        header = Path("/usr/include/standard_abi/mpi.h")
        self.assertTrue(_wrapper_selects_abi_header(["-DMPI_ABI"], header))
        self.assertFalse(_wrapper_selects_abi_header([], header))

    def intent_check(self, compile_flags, include_override=None):
        """Run the Open MPI intent check on a wrapper with these flags."""
        with tempfile.TemporaryDirectory() as tmp:
            include = Path(tmp) / "include"
            (include / "standard_abi").mkdir(parents=True)
            (include / "standard_abi" / "mpi.h").write_text(
                "#define MPI_H_ABI\n", encoding="utf-8")
            outputs = {
                "--showme:compile": compile_flags.format(include=include),
                "--showme:link": "-L/opt/ompi/lib -lmpi_abi",
            }

            def command_result(name, command, *_args, **_kwargs):
                return {"command": command, "returncode": 0, "log": None,
                        "stdout": outputs[command[-1]]}

            # Discovery falls back to <prefix>/include if the wrapper does
            # not report an include directory.
            tools = {"cross": {"open_mpi_paths": {
                "include": str(include), "library": "/opt/harness/lib"}}}
            if include_override is not None:
                include_override = include_override.format(include=include)
            with _environ("OMPI_ABI_TEST_INCLUDE_PATH", include_override), \
                    _environ("OMPI_ABI_TEST_LIBRARY_PATH", None), \
                    mock.patch("_abi_installed._command_result",
                               command_result):
                return _cross_wrapper_intent_check(
                    tools, {"base": Path(tmp), "logs": Path(tmp)},
                    "open_mpi", {"compile_wrapper": "mpicc_abi"})

    def test_intent_uses_the_flags_of_the_wrapper(self):
        # The directories that the test harness adds must not hide a wrapper
        # that does not report the right include directory.
        for flags, expected in (
                ("-DMPI_ABI -I{include}", "PASS"),
                ("-I{include}/standard_abi", "PASS"),
                ("-I{include}", "FAIL"),
                ("-DMPI_ABI", "FAIL"),
                ("-DMPI_ABI -I/opt/other/include", "FAIL")):
            with self.subTest(flags=flags):
                self.assertEqual(self.intent_check(flags)["result"], expected)

    def test_intent_reports_the_directories_of_the_wrapper(self):
        # Do not list directories that only the test harness added, such as
        # the one that the check says is missing.
        details = self.intent_check(
            "-DMPI_ABI -I/opt/other/include")["details"]
        self.assertEqual(details["missing"], ["standard_abi_include_path"])
        self.assertEqual(details["include_dirs"], ["/opt/other/include"])
        self.assertEqual(details["library_dirs"], ["/opt/ompi/lib"])

    def test_intent_honors_an_explicit_include_override(self):
        result = self.intent_check("-DMPI_ABI", "{include}")
        self.assertEqual(result["result"], "PASS")


class HostInterfaceTests(unittest.TestCase):
    """Finding the IPv4 interfaces with whichever tool the host has."""

    IFCONFIG = (
        "lo0: flags=8049<UP,LOOPBACK,RUNNING,MULTICAST> mtu 16384\n"
        "\tinet 127.0.0.1 netmask 0xff000000\n"
        "en0: flags=8863<UP,BROADCAST,SMART,RUNNING> mtu 1500\n"
        "\tinet6 fe80::1%en0 prefixlen 64 secured scopeid 0xb\n"
        "\tinet 192.0.2.1 netmask 0xffffff00 broadcast 192.0.2.255\n"
        "en1: flags=8863<UP,BROADCAST,SMART,RUNNING> mtu 1500\n"
        "\tether 00:00:5e:00:53:01\n")
    IP = (
        "1: lo    inet 127.0.0.1/8 scope host lo\\       "
        "valid_lft forever preferred_lft forever\n"
        "2: enp6s0    inet 192.0.2.1/24 brd 192.0.2.255 scope global "
        "enp6s0\\       valid_lft forever preferred_lft forever\n"
        "4: docker0    inet 198.51.100.1/24 brd 198.51.100.255 scope "
        "global docker0\\       valid_lft forever preferred_lft forever\n")

    def interfaces(self, outputs):
        """Find the interfaces on a host that only has these tools."""
        def run(command, **_kwargs):
            if command[0] not in outputs:
                raise FileNotFoundError(command[0])
            returncode, stdout = outputs[command[0]]
            return subprocess.CompletedProcess(
                command, returncode, stdout, "")

        with mock.patch("_abi_installed.subprocess.run", run):
            return _host_ipv4_interfaces()

    def test_ifconfig(self):
        self.assertEqual(
            self.interfaces({"ifconfig": (0, self.IFCONFIG)}),
            ["lo0", "en0"])

    def test_ip(self):
        expected = ["lo", "enp6s0", "docker0"]
        self.assertEqual(
            self.interfaces({"ip": (0, self.IP)}), expected)
        self.assertEqual(
            self.interfaces({"ifconfig": (1, ""), "ip": (0, self.IP)}),
            expected)

    def test_ip_takes_precedence(self):
        self.assertEqual(
            self.interfaces({"ifconfig": (0, self.IFCONFIG),
                             "ip": (0, self.IP)}),
            ["lo", "enp6s0", "docker0"])

    def test_ifconfig_is_the_fallback(self):
        # E.g., an ip whose output has a different format
        for ip in ((1, ""), (0, "unexpected output\n")):
            with self.subTest(ip=ip):
                self.assertEqual(
                    self.interfaces({"ifconfig": (0, self.IFCONFIG),
                                     "ip": ip}),
                    ["lo0", "en0"])

    def test_no_usable_tool(self):
        self.assertEqual(self.interfaces({}), [])
        self.assertEqual(self.interfaces({"ip": (1, "")}), [])


class FortranProbeContractTests(unittest.TestCase):
    """Keep the Fortran probes' coverage declarations honest.

    The C runtime probes get a bidirectional declared-vs-called
    preflight check at run time; the Fortran tables had no equivalent,
    which let declared-vs-called drift land silently.  Fortran calls
    procedures both through "call MPI_..." statements and as function
    references (e.g. MPI_Wtime()), so the strict direction here is
    called-but-undeclared; the reverse direction only requires that a
    declared name appear textually in the probe body.
    """

    CALL_RE = re.compile(r"(?im)^\s*call\s+(MPI_\w+)")

    def _check(self, probes):
        for probe in probes:
            body = probe.get("body", "")
            declared = set(probe.get("api_names", ()))
            declared |= set(probe.get("support_api_names", ()))
            called = {name for name in self.CALL_RE.findall(body)}
            called = {name for name in called
                      if not name.upper().startswith("MPI_T_")}
            undeclared = {name for name in called
                          if name not in declared}
            self.assertFalse(
                undeclared,
                "{0}: called but not declared: {1}".format(
                    probe["name"], sorted(undeclared)))
            lowered = body.lower()
            stale = {name for name in declared
                     if name.lower() not in lowered}
            self.assertFalse(
                stale,
                "{0}: declared but never referenced: {1}".format(
                    probe["name"], sorted(stale)))

    def test_runtime_probe_declarations(self):
        self._check(INSTALLED_FORTRAN_RUNTIME_PROBES)

    def test_compile_probe_declarations(self):
        self._check(INSTALLED_FORTRAN_COMPILE_PROBES)


class CrashXfailExitCodeTests(unittest.TestCase):
    """A probe must not exit with a status that means a known crash.

    The MPICH expected failure of mpit_pvar_all_handles is a segfault, which
    mpiexec reports as an exit status.  If the probe returned the same value
    for an ordinary failure, that failure would be hidden as the expected
    one.
    """

    RETURN_RE = re.compile(r"\breturn\s+(\d+)\s*;")

    def test_pvar_all_handles_returns_no_crash_status(self):
        probe, = [case for case in INSTALLED_C_ABI_PROBES
                  if "mpit_pvar_all_handles" == case["name"]]
        crash_codes = set(
            probe["xfail_run_implementation_exit_codes"]["mpich"])
        self.assertEqual({11, 139}, crash_codes)
        body = (Path(__file__).resolve().parent /
                probe["body_file"]).read_text(encoding="utf-8")
        returned = {int(code) for code in self.RETURN_RE.findall(body)}
        self.assertTrue(returned)
        self.assertFalse(returned & crash_codes)


if __name__ == "__main__":
    unittest.main()
