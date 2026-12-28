#!/usr/bin/env python3
#
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# Copyright (c) 2026      Triad National Security, LLC. All rights
#                         reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

"""Unit tests for the MPI binding generator.

The generator under ompi/mpi/bindings/ produces both the Open MPI
bindings and the MPI Forum (standard) ABI bindings.  A defect in it can
silently emit malformed bindings that are only caught at compile time --
or, for a naming/casing mistake, not until run time.

The functions exercised here are pure and deterministic: parameter
parsing, name mangling, prototype classification, and replacement
generation.  The rendering tests additionally drive real .c.in templates
through both the 'ompi' and 'standard' code paths, which is the part most
likely to regress when the ABI type hierarchy is extended.

No MPI installation, launcher, or compiler is required, so this runs
under `make check` (wired into check-local) and therefore in CI.

Keep this module Python 3.7 compatible.
"""

import argparse
import io
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest

# The generator is not an installed package; add its directory to the path
# so that "from ompi_bindings import ..." resolves.  Everything is located
# relative to this file so that VPATH builds work.
_TEST_DIR = Path(os.path.dirname(os.path.abspath(__file__)))
# ompi/test/bindings-generator -> top of the source tree is three levels up.
_TOP_SRCDIR = _TEST_DIR.parent.parent.parent
_BINDINGS_DIR = _TOP_SRCDIR / 'ompi' / 'mpi' / 'bindings'
_C_TEMPLATE_DIR = _TOP_SRCDIR / 'ompi' / 'mpi' / 'c'
_F08_TEMPLATE_DIR = _TOP_SRCDIR / 'ompi' / 'mpi' / 'fortran' / 'use-mpi-f08'
_MPI_H_IN = _TOP_SRCDIR / 'ompi' / 'include' / 'mpi.h.in'

sys.path.insert(0, str(_BINDINGS_DIR))

# c_header is the *other* generator: it emits the MPI Forum ABI mpi.h from
# pympistandard plus the ABI JSON, rather than from the .c.in templates.  It
# has a main() guard, so importing it here runs no work and needs neither
# pympistandard nor any command-line arguments.
import c_header                                         # noqa: E402
from ompi_bindings import c, consts, fortran, util      # noqa: E402
from ompi_bindings.c_type import Type                   # noqa: E402
from ompi_bindings.fortran_type import FortranType      # noqa: E402
from ompi_bindings.parser import Parameter, Prototype, ReturnType, SourceTemplate  # noqa: E402


def make_params(*texts):
    """Build a list of Parameters from 'TYPE name[:count[:outcount]]' text."""
    return [Parameter(text, type_constructor=Type.construct) for text in texts]


def make_prototype(name, *param_texts):
    """Build a Prototype with the given name and parameters."""
    return Prototype(name,
                     ReturnType('ERROR_CLASS', type_constructor=Type.construct),
                     make_params(*param_texts))


def render(template_name, abi_type):
    """Render a real .c.in template through the generator; return the text.

    Note that this drives c.ompi_abi() / c.standard_abi() directly, which is
    the code under test.  The '/* THIS FILE IS GENERATED ... */' banner is
    emitted by c.generate_source() around them, so it is not in this output.
    """
    template = SourceTemplate.load(str(_C_TEMPLATE_DIR / template_name),
                                   type_constructor=Type.construct)
    base_name = util.mpi_fn_name_from_base_fn_name(template.prototype.name)
    buf = io.StringIO()
    out = util.OutputFile(buf)
    if abi_type == 'ompi':
        c.ompi_abi(base_name, template, out)
    else:
        c.standard_abi(base_name, template, out)
    return buf.getvalue()


def render_fortran(template_name, lang):
    """Render a real mpi_f08 template; return the Fortran or C text.

    lang is 'fortran' for the Fortran procedure (api_f08_generated.F90), or
    'c' for the C wrapper that it calls (base/api_f08_generated.c).
    """
    template = SourceTemplate.load(str(_F08_TEMPLATE_DIR / template_name),
                                   type_constructor=FortranType.construct)
    buf = io.StringIO()
    fortran.print_binding(template.prototype, lang, util.OutputFile(buf),
                          template=template)
    return buf.getvalue()


def render_obj_handle_converter():
    """Render the MPI_T obj_handle standard-ABI dispatcher; return the text.

    This drives ABIConverterBuilder.generate_obj_handle_convert_fn() directly,
    which is the converter that MPI_T_Cvar/Event/Pvar_handle_alloc rely on to
    translate a standard-ABI predefined handle into its internal form.
    """
    buf = io.StringIO()
    builder = c.ABIConverterBuilder(util.OutputFile(buf))
    builder.generate_obj_handle_convert_fn()
    return buf.getvalue()


class TestParameterParsing(unittest.TestCase):
    """parser.Parameter understands the three 'name[:count[:outcount]]' forms."""

    def test_no_count(self):
        param, = make_params('COMM comm')
        self.assertEqual(param.type_name, 'COMM')
        self.assertEqual(param.name, 'comm')
        self.assertIsNone(param.count_param)
        self.assertIsNone(param.outcount_param)

    def test_count_only_defaults_outcount_to_count(self):
        # A single ':' means the output count is the same as the input
        # count.  This is deliberate, not an oversight: the ABI converter
        # emits "for (int i = 0; i < <outcount>; ++i)" when copying an
        # array back out, and for a parameter such as MPI_Waitsome's
        # "REQUEST_INOUT requests:incount" that bound is simply incount.
        # Do not "fix" this to None -- doing so emits a loop over NULL.
        param, = make_params('REQUEST_INOUT requests:incount')
        self.assertEqual(param.name, 'requests')
        self.assertEqual(param.count_param, 'incount')
        self.assertEqual(param.outcount_param, 'incount')

    def test_separate_outcount(self):
        # Two ':' gives a distinct output count.  Note that the outcount is
        # emitted verbatim into the generated loop bound, so the leading '*'
        # of MPI_Waitsome's "statuses:incount:*outcount" must be preserved:
        # the parameter is an int*, and the bound is the dereferenced value.
        param, = make_params('STATUS_OUT statuses:incount:*outcount')
        self.assertEqual(param.name, 'statuses')
        self.assertEqual(param.count_param, 'incount')
        self.assertEqual(param.outcount_param, '*outcount')

    def test_matches_the_real_waitsome_template(self):
        # Guard the parse of an actual in-tree prototype that uses all three
        # forms at once, so this test fails if waitsome.c.in and the parser
        # ever drift apart.
        template = SourceTemplate.load(str(_C_TEMPLATE_DIR / 'waitsome.c.in'),
                                       type_constructor=Type.construct)
        by_name = {p.name: p for p in template.prototype.params}
        self.assertIsNone(by_name['incount'].count_param)
        self.assertEqual(by_name['requests'].count_param, 'incount')
        self.assertEqual(by_name['requests'].outcount_param, 'incount')
        self.assertEqual(by_name['statuses'].count_param, 'incount')
        self.assertEqual(by_name['statuses'].outcount_param, '*outcount')

    def test_construct_forwards_counts_to_the_type(self):
        param, = make_params('STATUS_OUT statuses:incount:*outcount')
        constructed = param.construct(abi_type='standard')
        self.assertEqual(constructed.name, 'statuses')
        self.assertEqual(constructed.count_param, 'incount')
        self.assertEqual(constructed.outcount_param, '*outcount')


class TestNameMangling(unittest.TestCase):
    """The ABI name-mangling helpers.  Casing/suffix defects land here."""

    def test_abi_internal_name(self):
        self.assertEqual(util.abi_internal_name('MPI_MAX_INFO_KEY'),
                         'MPI_MAX_INFO_KEY_ABI_INTERNAL')

    def test_abi_tmp_name(self):
        self.assertEqual(util.abi_tmp_name('comm'), 'comm_tmp')

    def test_mpi_fn_name_from_base_fn_name(self):
        self.assertEqual(util.mpi_fn_name_from_base_fn_name('send'), 'MPI_Send')

    def test_mpit_fn_name_from_base_fn_name(self):
        self.assertEqual(util.mpit_fn_name_from_base_fn_name('category_get_info'),
                         'MPI_T_category_get_info')

    def test_ext_api_func_name_bigcount_suffix(self):
        self.assertEqual(util.ext_api_func_name('send'), 'MPI_Send')
        self.assertEqual(util.ext_api_func_name('send', bigcount=True), 'MPI_Send_c')

    def test_ext_api_func_name_profile_prefix(self):
        self.assertEqual(util.ext_api_func_name_profile('send'), 'PMPI_Send')
        self.assertEqual(util.ext_api_func_name_profile('send', bigcount=True),
                         'PMPI_Send_c')


class TestPrototypeClassification(unittest.TestCase):
    """The predicates that decide which variants get generated."""

    def test_has_bigcount(self):
        self.assertTrue(util.prototype_has_bigcount(
            make_prototype('send', 'BUFFER_CONST buf', 'COUNT count', 'COMM comm')))

    def test_has_no_bigcount(self):
        self.assertFalse(util.prototype_has_bigcount(
            make_prototype('comm_rank', 'COMM comm', 'INT_OUT rank')))

    def test_has_buffers_is_a_fortran_side_predicate(self):
        # prototype_has_buffers() is only consumed by fortran.py, and its
        # BUFFER_TYPE_NAMES list is the *Fortran* template vocabulary
        # (BUFFER / BUFFER_ASYNC / BUFFER_OUT / BUFFER_ASYNC_OUT).  The C
        # templates spell the send buffer BUFFER_CONST, which is deliberately
        # absent from that list: it is not a Fortran type name.  Do not "fix"
        # this by adding BUFFER_CONST -- that would change which Fortran
        # bindings get the TS/async treatment.
        self.assertTrue(util.prototype_has_buffers(
            make_prototype('send', 'BUFFER buf', 'COUNT count')))
        self.assertTrue(util.prototype_has_buffers(
            make_prototype('isend', 'BUFFER_ASYNC buf', 'COUNT count')))
        self.assertFalse(util.prototype_has_buffers(
            make_prototype('comm_rank', 'COMM comm', 'INT_OUT rank')))

    def test_needs_callback_wrappers(self):
        self.assertTrue(util.prototype_needs_callback_wrappers(
            make_prototype('comm_create_keyval',
                           'COMM_COPY_ATTR_FUNCTION comm_copy_attr_fn',
                           'COMM_DELETE_ATTR_FUNCTION comm_delete_attr_fn',
                           'ATTR_KEY_OUT comm_keyval')))

    def test_does_not_need_callback_wrappers(self):
        self.assertFalse(util.prototype_needs_callback_wrappers(
            make_prototype('send', 'BUFFER_CONST buf', 'COUNT count', 'COMM comm')))


class TestFortranProcedureKind(unittest.TestCase):
    """The return type of an mpi_f08 template gives the kind of procedure."""

    @staticmethod
    def prototype(return_type):
        return Prototype('x', ReturnType(return_type, type_constructor=FortranType.construct), [])

    def test_void_is_a_subroutine_with_ierror(self):
        self.assertFalse(util.prototype_is_function(self.prototype('VOID')))
        self.assertTrue(util.prototype_has_ierror(self.prototype('VOID')))

    def test_void_no_ierror_is_a_subroutine_without_ierror(self):
        self.assertFalse(util.prototype_is_function(self.prototype('VOID_NO_IERROR')))
        self.assertFalse(util.prototype_has_ierror(self.prototype('VOID_NO_IERROR')))

    def test_other_types_are_functions_without_ierror(self):
        self.assertTrue(util.prototype_is_function(self.prototype('AINT')))
        self.assertFalse(util.prototype_has_ierror(self.prototype('AINT')))

    def test_every_template_uses_a_known_return_type(self):
        # Anything but VOID or VOID_NO_IERROR is taken as the type of a
        # function, so a misspelling (e.g. "void") would not be noticed
        # until the generator failed to find that type.
        for path in sorted(_F08_TEMPLATE_DIR.glob('*.c.in*')):
            with self.subTest(template=path.name):
                template = SourceTemplate.load(str(path),
                                               type_constructor=FortranType.construct)
                name = template.prototype.return_type.type_name
                self.assertTrue(name in (util.IERROR_RETURN_TYPE_NAME,
                                         util.NO_IERROR_RETURN_TYPE_NAME)
                                or name in FortranType.TYPES, name)


class TestFortranRendering(unittest.TestCase):
    """Real mpi_f08 templates render as subroutines or functions."""

    def test_subroutine(self):
        text = render_fortran('comm_rank.c.in', 'fortran')
        self.assertIn('subroutine MPI_Comm_rank_f08(', text)
        self.assertIn('end subroutine MPI_Comm_rank_f08', text)
        self.assertIn('INTEGER, OPTIONAL, INTENT(OUT) :: ierror', text)
        self.assertIn('call ompi_comm_rank_wrapper_f08(', text)
        self.assertIn('void ompi_comm_rank_wrapper_f08(',
                      render_fortran('comm_rank.c.in', 'c'))

    def test_function(self):
        text = render_fortran('aint_add.c.in', 'fortran')
        self.assertIn('function MPI_Aint_add_f08(', text)
        self.assertIn('end function MPI_Aint_add_f08', text)
        self.assertIn('INTEGER(MPI_ADDRESS_KIND) :: MPI_Aint_add_f08', text)
        # The interface of the C wrapper is a function too
        self.assertIn('function ompi_aint_add_wrapper_f08(', text)
        self.assertIn('INTEGER(MPI_ADDRESS_KIND) :: ompi_aint_add_wrapper_f08', text)
        self.assertIn('MPI_Aint_add_f08 = ompi_aint_add_wrapper_f08(', text)
        self.assertNotIn('subroutine', text)
        self.assertNotIn('ierror', text)
        text = render_fortran('aint_add.c.in', 'c')
        self.assertIn('MPI_Aint ompi_aint_add_wrapper_f08(MPI_Aint *base, MPI_Aint *', text)
        self.assertNotIn('ierr', text)

    def test_pcontrol_has_no_ierror(self):
        # The standard defines MPI_PCONTROL(LEVEL) without ierror in all the
        # Fortran bindings; a required ierror in the use mpi interface
        # would reject the standard call
        text = render_fortran('pcontrol.c.in', 'fortran')
        self.assertIn('subroutine MPI_Pcontrol_f08(level)', text)
        self.assertNotIn('ierr', text)
        self.assertIn('void ompi_pcontrol_wrapper_f08(MPI_Fint *level)',
                      render_fortran('pcontrol.c.in', 'c'))
        for gen_f90 in (False, True):
            with self.subTest(gen_f90=gen_f90):
                text = TestLogicalArrayCartdim.interface('pcontrol.c.in', gen_f90=gen_f90)
                self.assertNotIn('ierror', text)

    def test_dist_graph_neighbors_weights_have_no_intent(self):
        # The standard gives sourceweights and destweights no INTENT, since
        # either may be MPI_UNWEIGHTED (and both may be in one call); the
        # sources and destinations stay INTENT(OUT)
        texts = [render_fortran('dist_graph_neighbors.c.in', 'fortran')]
        texts += [TestLogicalArrayCartdim.interface('dist_graph_neighbors.c.in',
                                                    gen_f90=gen_f90)
                  for gen_f90 in (False, True)]
        for text in texts:
            with self.subTest(text=text[:60]):
                for name in ('sourceweights', 'destweights'):
                    self.assertRegex(text, r'INTEGER :: %s\(\*\)' % name)
                    self.assertNotRegex(text, r'INTENT\(\w+\) :: %s\(' % name)
                self.assertIn('INTEGER, INTENT(OUT) :: sources(maxindegree)', text)
                self.assertIn('INTEGER, INTENT(OUT) :: destinations(maxoutdegree)',
                              text)


class TestLogicalArrayCartdim(unittest.TestCase):
    """remain_dims of MPI_Cart_sub, whose length is the comm's ndims."""

    @staticmethod
    def interface(template_name, gen_f90=False):
        """Return the mpi_f08 (or use mpi) interface of a template."""
        template = SourceTemplate.load(str(_F08_TEMPLATE_DIR / template_name),
                                       type_constructor=FortranType.construct)
        buf = io.StringIO()
        fortran.FortranBinding(template.prototype, util.OutputFile(buf),
                               template=template, gen_f90=gen_f90).print_interface()
        return buf.getvalue()

    @staticmethod
    def renamed(template_name, param_names):
        """Return the Fortran procedure with the dummy arguments renamed."""
        template = SourceTemplate.load(str(_F08_TEMPLATE_DIR / template_name),
                                       type_constructor=FortranType.construct)
        buf = io.StringIO()
        fortran.print_binding(template.prototype, 'fortran', util.OutputFile(buf),
                              template=template, param_names=param_names)
        return buf.getvalue()

    def test_fortran_converts_to_a_c_int_copy_sized_from_the_topology(self):
        text = render_fortran('cart_sub.c.in', 'fortran')
        self.assertIn('LOGICAL, INTENT(IN) :: remain_dims(*)', text)
        self.assertIn('INTEGER(c_int), ALLOCATABLE :: c_remain_dims(:)', text)
        self.assertIn('call ompi_f08_cart_sub_ndims(comm%MPI_VAL, remain_dims_ndims)', text)
        # Sizing the copy must not call an error handler: MPI_Cart_sub
        # reports an invalid communicator itself
        self.assertNotIn('ompi_topo_test_wrapper_f08', text)
        self.assertNotIn('ompi_cartdim_get_wrapper_f08', text)
        self.assertIn('allocate(c_remain_dims(remain_dims_ndims))', text)
        self.assertIn('c_remain_dims = merge(1_c_int, 0_c_int, '
                      'remain_dims(1:remain_dims_ndims))', text)
        self.assertRegex(text, r'call ompi_cart_sub_wrapper_f08\(comm%MPI_VAL, *&\n *c_remain_dims,')
        # Without an explicit interface, this would be the mpif.h binding
        self.assertNotIn('PMPI_Cartdim_get', text)

    def test_c_binding_interface_takes_a_c_int_array(self):
        text = render_fortran('cart_sub.c.in', 'fortran')
        # (*), not (:): an assumed-shape dummy would pass C a descriptor
        self.assertIn('            INTEGER(c_int), INTENT(IN) :: remain_dims(*)', text)
        self.assertNotRegex(text, r'INTENT\(IN\) :: \w+\(:\)')
        # The bindings called to size the copy are in the same interface block
        self.assertEqual(text.count('    interface\n'), 1)
        for name in ('ompi_cart_sub_wrapper_f08', 'ompi_f08_cart_sub_ndims'):
            self.assertIn(f'BIND(C, name="{name}")', text)
            self.assertIn(f'end subroutine {name}', text)
        self.assertIn('void ompi_cart_sub_wrapper_f08(MPI_Fint *comm, int *remain_dims, '
                      'MPI_Fint *newcomm, MPI_Fint *ierr)',
                      render_fortran('cart_sub.c.in', 'c'))

    def test_interfaces_declare_only_the_dummy_arguments(self):
        for gen_f90 in (False, True):
            with self.subTest(gen_f90=gen_f90):
                text = self.interface('cart_sub.c.in', gen_f90=gen_f90)
                self.assertIn('LOGICAL, INTENT(IN) :: remain_dims(*)', text)
                self.assertNotIn('c_int', text)
                self.assertNotIn('MPI_CART', text)
                self.assertNotIn('ompi_f08_cart_sub_ndims', text)

    def test_count_param_follows_renamed_parameters(self):
        text = self.renamed('cart_sub.c.in', ['c', 'rd', 'nc'])
        self.assertIn('call ompi_f08_cart_sub_ndims(c%MPI_VAL, rd_ndims)', text)
        self.assertIn('merge(1_c_int, 0_c_int, rd(1:rd_ndims))', text)
        # The same for LOGICAL_ARRAY periods:ndims
        text = self.renamed('cart_create.c.in', ['co', 'n', 'd', 'p', 'r', 'cc'])
        self.assertIn('LOGICAL, INTENT(IN) :: p(n)', text)
        self.assertIn('INTEGER :: c_p(n)', text)

    def test_needs_a_communicator(self):
        param = FortranType.construct('LOGICAL_ARRAY_CARTDIM', name='remain_dims',
                                      fn_name='cart_sub')
        with self.assertRaises(util.BindingError):
            param.pre_c_call()


class TestStatusConversion(unittest.TestCase):
    """MPI_Status_f2f08 and MPI_Status_f082f take a TYPE(MPI_Status) in both
    the mpi and the mpi_f08 module."""

    def test_f08_status_is_a_derived_type_with_intent(self):
        cases = (('status_f2f08.c.in', 'OUT'), ('status_f082f.c.in', 'IN'))
        for template_name, intent in cases:
            for gen_f90, module in ((False, 'mpi_f08_types'), (True, 'mpi_types')):
                with self.subTest(template=template_name, gen_f90=gen_f90):
                    text = TestLogicalArrayCartdim.interface(template_name,
                                                             gen_f90=gen_f90)
                    self.assertIn(f'TYPE(MPI_Status), INTENT({intent}) :: f08_status',
                                  text)
                    self.assertRegex(text, rf'use :: {module}, only: .*MPI_Status\b')
                    self.assertNotIn('f08_status(MPI_STATUS_SIZE)', text)

    @staticmethod
    def generate_interface(template_name, fort_std):
        """Return the interface file generated from one template."""
        args = argparse.Namespace(prototype_files=[str(_F08_TEMPLATE_DIR / template_name)],
                                  fort_std=fort_std, pympistd_dir=None, lang=None)
        # Without pympistandard, the generator keeps the template's names;
        # do not leave that cached for other tests.
        saved = fortran._STANDARD_PARAMETER_NAMES
        fortran._STANDARD_PARAMETER_NAMES = None
        try:
            buf = io.StringIO()
            fortran.generate_interface(args, util.OutputFile(buf))
        finally:
            fortran._STANDARD_PARAMETER_NAMES = saved
        return buf.getvalue()

    def test_use_mpi_interface_needs_the_mpi_types_module(self):
        # The use mpi module gets TYPE(MPI_Status) from mpi_types, which is
        # only built if OMPI_FORTRAN_HAVE_TYPE_MPI_STATUS
        guard = '#if OMPI_FORTRAN_HAVE_TYPE_MPI_STATUS\n'
        for template_name, name in (('status_f2f08.c.in', 'MPI_Status_f2f08'),
                                    ('status_f082f.c.in', 'MPI_Status_f082f')):
            with self.subTest(template=template_name):
                text = self.generate_interface(template_name, 'f90')
                self.assertIn(guard + f'interface {name}\n', text)
                self.assertIn(f'end interface {name}\n#endif\n', text)
                # mpi_f08 always has mpi_f08_types
                self.assertNotIn('OMPI_FORTRAN_HAVE_TYPE_MPI_STATUS',
                                 self.generate_interface(template_name, 'f08'))
        self.assertNotIn('OMPI_FORTRAN_HAVE_TYPE_MPI_STATUS',
                         self.generate_interface('status_get_error.c.in', 'f90'))


class TestStringOutLength(unittest.TestCase):
    """CHAR_ARRAY_OUT passes C the length of the caller's string."""

    def test_open_port(self):
        # The mpi_f08 interface has the standard's length...
        self.assertIn('CHARACTER(LEN=MPI_MAX_PORT_NAME), INTENT(OUT) :: port_name',
                      TestLogicalArrayCartdim.interface('open_port.c.in'))
        # ...but the procedure takes any, so len() is the caller's
        text = render_fortran('open_port.c.in', 'fortran')
        self.assertIn('    CHARACTER(LEN=*), INTENT(OUT) :: port_name\n', text)
        self.assertNotIn('LEN=MPI_MAX_PORT_NAME', text)
        self.assertIn('len(port_name, KIND=C_INT)', text)
        # The mpi module's interface is CHARACTER*(*)
        self.assertIn('CHARACTER(LEN=*), INTENT(OUT) :: port_name',
                      TestLogicalArrayCartdim.interface('open_port.c.in', gen_f90=True))


class TestPrototypeFileLists(unittest.TestCase):
    """Every template is listed in the Makefile.prototype_files that build it.

    A template that is not listed is silently not built.  The mpi_f08 list
    has every template but the *_f90.c.in ones, which replace a template of
    the same name without the suffix for use mpi.  The use mpi
    (use-mpi-ignore-tkr) list has those instead of the templates they
    replace, and every other template.  Both lists have the *_cptr
    templates; the generator omits them for mpi_f08.
    """

    _TKR_DIR = _F08_TEMPLATE_DIR.parent / 'use-mpi-ignore-tkr'

    @staticmethod
    def listed(path):
        """Return the templates listed in a Makefile.prototype_files."""
        text = (path / 'Makefile.prototype_files').read_text()
        body = text.split('prototype_files =', 1)[1].replace('\\\n', ' ')
        return body.split('\n', 1)[0].split()

    @staticmethod
    def templates():
        return {p.name for p in _F08_TEMPLATE_DIR.iterdir()
                if re.search(r'\.c\.in(_nbc|_obc)?$', p.name)}

    def check_list(self, path, expected):
        names = self.listed(path)
        self.assertEqual(len(names), len(set(names)), f'{path}: listed twice')
        self.assertEqual(sorted(expected - set(names)), [], f'{path}: not listed')
        self.assertEqual(sorted(set(names) - expected), [], f'{path}: listed, not expected')

    def test_mpi_f08(self):
        expected = {t for t in self.templates() if not t.endswith('_f90.c.in')}
        self.check_list(_F08_TEMPLATE_DIR, expected)

    def test_use_mpi(self):
        templates = self.templates()
        f90 = {t for t in templates if t.endswith('_f90.c.in')}
        replaced = {t[:-len('_f90.c.in')] + '.c.in' for t in f90}
        self.assertTrue(replaced <= templates, 'an _f90 template replaces nothing')
        self.check_list(self._TKR_DIR, templates - replaced)


class TestLogicalTemplateComments(unittest.TestCase):
    """Templates with LOGICAL arguments say how their C code receives them."""

    def test_every_logical_argument_is_described(self):
        # The generated Fortran converts LOGICAL arguments to integers, which
        # is easy to miss when looking only at a template, so each template
        # with one has a comment before its PROTOTYPE naming each LOGICAL
        # argument and its type, and pointing to docs/developers/bindings.rst.
        found = False
        for path in sorted(_F08_TEMPLATE_DIR.glob('*.c.in*')):
            template = SourceTemplate.load(str(path),
                                           type_constructor=FortranType.construct)
            params = [param for param in template.prototype.params
                      if param.type_name.startswith('LOGICAL')]
            if not params:
                continue
            found = True
            header = ' '.join(line.lstrip(' */') for line in template.header)
            with self.subTest(template=path.name):
                self.assertIn('docs/developers/bindings.rst', header)
                for param in params:
                    self.assertRegex(header, r'\b{}\b'.format(param.name))
                    self.assertRegex(header, r'\({}[:)]'.format(param.type_name))
        self.assertTrue(found)


class TestOutputArguments(unittest.TestCase):
    """An argument that MPI writes to is declared as in the standard."""

    def standard_params(self, prefix):
        """Return [(template file name, template, [(param, standard param)])]
        for the templates with a parameter whose type starts with prefix."""
        apis = json.loads((_TOP_SRCDIR / 'docs' / 'mpi-standard-apis.json').read_text())
        result = []
        for path in sorted(_F08_TEMPLATE_DIR.glob('*.c.in*')):
            template = SourceTemplate.load(str(path),
                                           type_constructor=FortranType.construct)
            params = template.prototype.params
            if not any(param.type_name.startswith(prefix) for param in params):
                continue
            name = 'mpi_' + template.prototype.name
            if name not in apis and name.endswith('_cptr'):
                name = name[:-len('_cptr')]
            with self.subTest(template=path.name):
                self.assertIn(name, apis)
                std_params = [param for param in apis[name]['parameters']
                              if 'ierror' != param['name']]
                self.assertEqual(len(std_params), len(params))
                result.append((path.name, template, list(zip(params, std_params))))
        return result

    def test_standard_out_buffers_are_buffer_out(self):
        # BUFFER and BUFFER_ASYNC are INTENT(IN), so a compiler may keep
        # the caller's values of a receive buffer across the call.  Check
        # each template against the directions in the MPI standard.  The
        # other way around is harmless (MPI_Precv_init's buffer is IN in
        # the standard, but it is a receive buffer).
        checked = 0
        for template_name, _, pairs in self.standard_params('BUFFER'):
            for param, std_param in pairs:
                if (param.type_name.startswith('BUFFER')
                        and std_param['param_direction'] in ('out', 'inout')):
                    with self.subTest(template=template_name, param=param.name):
                        self.assertTrue(param.type_name.endswith('_OUT'),
                                        f'{std_param["name"]} is '
                                        f'{std_param["param_direction"]}')
            checked += 1
        self.assertGreater(checked, 100)

    def test_out_statuses_have_no_intent(self):
        # The standard declares an output status without INTENT(OUT): MPI
        # does not set its MPI_ERROR field (or, for an array of statuses,
        # only with MPI_ERR_IN_STATUS), and INTENT(OUT) would let the
        # compiler drop the caller's value of it.
        checked = 0
        for template_name, template, pairs in self.standard_params('STATUS'):
            for param, std_param in pairs:
                if 'STATUS' != std_param['kind'] or 'out' != std_param['param_direction']:
                    continue
                for gen_f90 in (False, True):
                    declaration = param.construct(fn_name=template.prototype.name,
                                                  gen_f90=gen_f90).declare()
                    with self.subTest(template=template_name, gen_f90=gen_f90):
                        self.assertNotIn('INTENT', declaration)
                    checked += 1
        self.assertGreater(checked, 50)


class TestGenerateReplacements(unittest.TestCase):
    """c.generate_replacements() maps the MPI_MAX_* constants."""

    def test_unmangled_is_identity(self):
        replacements = c.generate_replacements(mangle_names=False)
        self.assertEqual(sorted(replacements), sorted(consts.MAX_STRING_LEN_CONSTANTS))
        for key, value in replacements.items():
            self.assertEqual(key, value)

    def test_mangled_appends_abi_internal(self):
        replacements = c.generate_replacements(mangle_names=True)
        self.assertEqual(sorted(replacements), sorted(consts.MAX_STRING_LEN_CONSTANTS))
        for key, value in replacements.items():
            self.assertEqual(value, '{}_ABI_INTERNAL'.format(key))

    def test_covers_the_constants_the_templates_actually_use(self):
        # The body substitution is '@KEY@' -> value, so a constant that a
        # template references but that is missing from MAX_STRING_LEN_CONSTANTS
        # would be emitted verbatim into the standard ABI source and fail to
        # compile (or, worse, resolve to the wrong value).
        self.assertIn('MPI_MAX_ERROR_STRING', consts.MAX_STRING_LEN_CONSTANTS)
        self.assertIn('MPI_MAX_OBJECT_NAME', consts.MAX_STRING_LEN_CONSTANTS)


class TestTypeRegistry(unittest.TestCase):
    """The Type.add_type() registry backing both ABIs."""

    def test_both_registries_are_populated(self):
        self.assertTrue(Type.PARAMS_OMPI_ABI)
        self.assertTrue(Type.PARAMS_STANDARD_ABI)

    def test_construct_dispatches_per_abi(self):
        ompi_comm = Type.construct('ompi', 'COMM', name='comm')
        standard_comm = Type.construct('standard', 'COMM', name='comm')
        self.assertEqual(ompi_comm.name, 'comm')
        self.assertEqual(standard_comm.name, 'comm')
        # The standard ABI has to convert the handle, so it must use a
        # distinct class from the OMPI one.
        self.assertIsNot(type(ompi_comm), type(standard_comm))

    def test_construct_rejects_an_unknown_abi(self):
        with self.assertRaises(RuntimeError):
            Type.construct('nonesuch', 'COMM', name='comm')

    def test_standard_abi_types_use_a_tmp_argument(self):
        # StandardABIType passes a converted temporary to the back end rather
        # than the user's handle; if this regressed, the generated code would
        # hand an ABI handle straight to the OMPI internals.
        standard_comm = Type.construct('standard', 'COMM', name='comm')
        self.assertEqual(standard_comm.tmpname, 'comm_tmp')
        self.assertEqual(standard_comm.argument, 'comm_tmp')

    def test_every_standard_type_is_also_an_ompi_type(self):
        # A type registered only for the standard ABI could never be used by a
        # template, since every template is generated for both ABIs.
        missing = set(Type.PARAMS_STANDARD_ABI) - set(Type.PARAMS_OMPI_ABI)
        self.assertEqual(missing, set())


class TestTemplateRendering(unittest.TestCase):
    """Real templates render through both ABI paths without raising."""

    # Chosen to cover the interesting generator paths: a plain
    # buffer/count function (bigcount variants), one with user callbacks
    # (callback wrapper emission), and one with a separate outcount (the
    # array copy-back loop).
    TEMPLATES = {
        'send.c.in': 'MPI_Send',
        'comm_create_keyval.c.in': 'MPI_Comm_create_keyval',
        'waitsome.c.in': 'MPI_Waitsome',
    }

    def test_renders_for_both_abis(self):
        for template_name, public_name in sorted(self.TEMPLATES.items()):
            for abi_type in ('ompi', 'standard'):
                with self.subTest(template=template_name, abi=abi_type):
                    text = render(template_name, abi_type)
                    self.assertTrue(text.strip())
                    # Both ABIs must define the public entry point...
                    self.assertIn(public_name, text)
                    # ...and the profiling alias must be set up for it.
                    self.assertIn('P' + public_name, text)

    def test_ompi_render_emits_the_public_symbol(self):
        text = render('send.c.in', 'ompi')
        self.assertIn('MPI_Send', text)

    def test_bigcount_variant_is_emitted_only_when_applicable(self):
        # send() has a COUNT, so it gets the _c variant; comm_create_keyval()
        # does not.
        self.assertIn('MPI_Send_c', render('send.c.in', 'ompi'))
        self.assertNotIn('MPI_Comm_create_keyval_c',
                         render('comm_create_keyval.c.in', 'ompi'))

    def test_standard_render_uses_the_internal_back_end_name(self):
        # The standard ABI entry point must call the internal ompi_abi_*
        # shim, never the public MPI_* symbol of the upper layer.
        text = render('send.c.in', 'standard')
        self.assertIn('ompi_abi_send', text)

    def test_standard_render_emits_callback_wrappers(self):
        # comm_create_keyval takes user callbacks, which the standard ABI must
        # wrap so that the user's function sees ABI handles.
        text = render('comm_create_keyval.c.in', 'standard')
        self.assertIn('MPI_Comm_create_keyval', text)
        self.assertIn('_ABI_INTERNAL', text)

    def test_standard_render_uses_the_outcount_as_the_copy_back_bound(self):
        # MPI_Waitsome writes only *outcount entries, so the ABI status
        # copy-back loop must be bounded by *outcount, not by incount.
        text = render('waitsome.c.in', 'standard')
        self.assertIn('*outcount', text)


class TestObjHandleConverter(unittest.TestCase):
    """The MPI_T obj_handle standard-ABI dispatcher.

    MPI_T_Cvar_handle_alloc / MPI_T_Event_handle_alloc / MPI_T_Pvar_handle_alloc
    accept a generic obj_handle whose concrete type is not known from the
    signature.  Under the standard ABI that handle arrives as a small integer
    and must be routed to the right per-type converter based on its value.  The
    dispatcher is generated by iterating the shared consts.* predefined-handle
    lists, so every predefined handle those lists know about -- and only those
    -- must appear here.  A defect misroutes a handle to the wrong converter or
    (worse) lets a predefined integer fall through as if it were a real
    internal pointer, which crashes at run time.
    """

    # Maps each obj_handle family list in consts to the converter the
    # dispatcher must use for it.  Mirrors ABIConverterBuilder.
    FAMILIES = {
        'RESERVED_COMMUNICATORS': consts.ConvertFuncs.COMM,
        'PREDEFINED_DATATYPES': consts.ConvertFuncs.DATATYPE,
        'PREDEFINED_OPTIONAL_FORTRAN_DATATYPES': consts.ConvertFuncs.DATATYPE,
        'RESERVED_ERRHANDLERS': consts.ConvertFuncs.ERRHANDLER,
        'RESERVED_FILES': consts.ConvertFuncs.FILE,
        'RESERVED_GROUPS': consts.ConvertFuncs.GROUP,
        'RESERVED_OPS': consts.ConvertFuncs.OP,
        'RESERVED_REQUESTS': consts.ConvertFuncs.REQUEST,
        'RESERVED_WINDOWS': consts.ConvertFuncs.WIN,
        'RESERVED_MESSAGES': consts.ConvertFuncs.MESSAGE,
        'RESERVED_INFOS': consts.ConvertFuncs.INFO,
        'RESERVED_SESSIONS': consts.ConvertFuncs.SESSION,
    }

    @classmethod
    def setUpClass(cls):
        cls.text = render_obj_handle_converter()

    def test_null_is_passed_through_untouched(self):
        # A NULL obj_handle is legal (an unbound cvar/pvar) and must never be
        # fed to a converter.
        self.assertIn('if (NULL == obj_handle) {', self.text)

    def test_every_predefined_handle_is_routed(self):
        # This is the regression guard for the original bug: predefined
        # datatypes above the first few (e.g. MPI_INT8_T, MPI_INTEGER8),
        # MPI_GROUP_EMPTY, and MPI_INFO_ENV were silently dropped.  Require
        # the mangled ABI name of *every* predefined handle to be tested.
        for list_name in self.FAMILIES:
            for name in getattr(consts, list_name):
                mangled = util.abi_internal_name(name)
                with self.subTest(handle=name):
                    self.assertIn(mangled, self.text)

    def test_each_family_calls_its_converter(self):
        for list_name, convert_fn in self.FAMILIES.items():
            if not getattr(consts, list_name):
                continue
            with self.subTest(family=list_name):
                self.assertIn(f'{convert_fn}(obj_handle)', self.text)

    def test_unrecognized_handle_falls_through_unchanged(self):
        # User-created handles are real internal pointers with large values and
        # must be returned as-is; the function's final statement does that.
        self.assertTrue(self.text.rstrip().rstrip('}').rstrip().endswith(
            'return obj_handle;'))

    def test_pointer_round_trip_uses_uintptr_t(self):
        # The pointer<->integer comparison must go through uintptr_t so it is
        # correct (and warning-free) on both 32- and 64-bit targets.
        self.assertIn('uintptr_t obj_value = (uintptr_t) obj_handle;', self.text)
        self.assertNotIn('uint64_t', self.text)


def render_converters(*method_names):
    """Render the named ABIConverterBuilder functions; return the text."""
    buf = io.StringIO()
    builder = c.ABIConverterBuilder(util.OutputFile(buf))
    for method_name in method_names:
        getattr(builder, method_name)()
    return buf.getvalue()


class TestPvarHandleConverters(unittest.TestCase):
    """Predefined MPI_T pvar handles are converted in both directions.

    MPI_T_PVAR_ALL_HANDLES used to be passed through unconverted, so the
    back end dereferenced its ABI value (1) as if it were a real handle.
    """

    NAMES = ('MPI_T_PVAR_HANDLE_NULL', 'MPI_T_PVAR_ALL_HANDLES')

    def test_abi_to_intern(self):
        text = render_converters('generate_pvar_handle_convert_fn')
        for name in self.NAMES:
            with self.subTest(handle=name):
                self.assertRegex(text, r'%s == pvar_handle\) \{\s+return %s;' % (
                    util.abi_internal_name(name), name))

    def test_intern_to_abi(self):
        text = render_converters('generate_pvar_handle_convert_fn_intern_to_abi')
        for name in self.NAMES:
            with self.subTest(handle=name):
                self.assertRegex(text, r'%s == pvar_handle\) \{\s+return %s;' % (
                    name, util.abi_internal_name(name)))


class TestTypeContentsConverters(unittest.TestCase):
    """MPI_Type_get_contents[_c] must return ABI values for MPI constants."""

    def test_constants_are_converted_to_abi_values(self):
        text = render_converters(
            'generate_subarray_order_convert_fn_intern_to_abi',
            'generate_subarray_distrib_types_convert_fn_intern_to_abi',
            'generate_subarray_dargs_types_convert_fn_intern_to_abi')
        for name in (consts.SUBARRAY_ORDER_TYPES +
                     consts.SUBARRAY_DISTRIB_TYPES +
                     consts.SUBARRAY_DARGS_TYPES):
            with self.subTest(constant=name):
                self.assertRegex(text, r'\(%s == \w+\) \{\s+return %s;' % (
                    name, util.abi_internal_name(name)))

    def test_only_the_standard_abi_templates_convert(self):
        # The Open MPI ABI returns its own values, so the conversions must
        # be inside an OMPI_ABI_SRC block in both templates.
        to_abi = consts.ConvertOMPIToStandard
        for name in ('type_get_contents.c.in_nbc',
                     'type_get_contents_c.c.in_obc'):
            text = (_C_TEMPLATE_DIR / name).read_text()
            for convert_fn in (to_abi.SUBARRAY_ORDER,
                               to_abi.SUBARRAY_DISTRIB_TYPES,
                               to_abi.SUBARRAY_DARGS_TYPES):
                with self.subTest(template=name, function=convert_fn):
                    self.assertRegex(
                        text,
                        r'#if OMPI_ABI_SRC\n[^#]*%s\([^#]*#endif' % convert_fn)


class TestSharedDomainKnowledge(unittest.TestCase):
    """The two ABI generators must agree, and must agree with mpi.h.

    The binding generator (bindings.py / ompi_bindings) is driven by the
    .c.in templates; the ABI header generator (c_header.py) is driven by
    pympistandard plus the ABI JSON.  Anything they both depend on lives in
    ompi_bindings/consts.py so that it cannot be defined twice and drift.
    These tests fail if someone reintroduces a second copy.
    """

    def test_the_two_generators_share_one_abi_suffix(self):
        self.assertEqual(c_header.ABI_INTERNAL, consts.ABI_INTERNAL_SUFFIX)
        # ...and util.abi_internal_name() must apply that same suffix, since
        # the emitted bindings have to match the emitted header exactly.
        self.assertEqual(util.abi_internal_name('MPI_Comm'),
                         'MPI_Comm' + consts.ABI_INTERNAL_SUFFIX)

    def test_the_two_generators_share_one_deprecated_list(self):
        self.assertIs(c_header.DEPRECATED_FUNCTIONS, consts.DEPRECATED_FUNCTIONS)
        self.assertIs(c_header.DEPRECATED_CALLBACK_TYPEDEFS,
                      consts.DEPRECATED_CALLBACK_TYPEDEFS)

    def test_the_abi_header_mangles_every_shared_handle_type(self):
        # c_header.INTERNAL_DATATYPES legitimately carries extra entries of its
        # own (MPI_Status, the callback typedefs, the MPI_T types), but it must
        # cover every opaque handle the binding generator knows about, or the
        # header and the bindings would disagree about which types are mangled.
        missing = set(consts.C_HANDLES) - set(c_header.INTERNAL_DATATYPES)
        self.assertEqual(missing, set())


class TestDeprecatedFunctionsMatchMpiH(unittest.TestCase):
    """consts.DEPRECATED_FUNCTIONS must not drift away from mpi.h.in.

    The list says which symbols the MPI Forum has deprecated or removed, and
    is what prunes them out of the generated Forum ABI header.  Open MPI
    separately records the same fact in ompi/include/mpi.h.in, by marking the
    functions __mpi_interface_deprecated__ / __mpi_interface_removed__.  If
    those two ever disagree, the ABI header is wrong.
    """

    # These entries are constants, not functions, so they cannot carry a
    # deprecation *attribute* in mpi.h.in -- but they must still exist there.
    NON_FUNCTION_ENTRIES = frozenset([
        'MPI_LB',
        'MPI_UB',
        'MPI_COMBINER_HVECTOR_INTEGER',
        'MPI_COMBINER_HINDEXED_INTEGER',
        'MPI_COMBINER_STRUCT_INTEGER',
    ])

    @classmethod
    def setUpClass(cls):
        with open(str(_MPI_H_IN)) as fp:
            cls.mpi_h = fp.read()

    def test_every_entry_exists_in_mpi_h(self):
        # A name that Open MPI does not actually provide has no business being
        # in a list whose job is to *remove* things from the ABI header.
        for name in consts.DEPRECATED_FUNCTIONS:
            with self.subTest(name=name):
                self.assertRegex(self.mpi_h, r'\b%s\b' % re.escape(name))

    def test_every_deprecated_typedef_is_declared_in_mpi_h(self):
        # These are only excluded from the standard ABI header: Open MPI's own
        # mpi.h must still provide them.
        self.assertTrue(consts.DEPRECATED_CALLBACK_TYPEDEFS)
        for name in consts.DEPRECATED_CALLBACK_TYPEDEFS:
            with self.subTest(name=name):
                self.assertRegex(
                    self.mpi_h,
                    r'(?m)^\s*typedef\s+int\s+\(%s\)\(' % re.escape(name))

    def test_every_deprecated_function_is_marked_in_mpi_h(self):
        for name in consts.DEPRECATED_FUNCTIONS:
            if name in self.NON_FUNCTION_ENTRIES:
                continue
            with self.subTest(name=name):
                declarations = re.findall(r'\b%s\b[^;]{0,600}?;' % re.escape(name),
                                          self.mpi_h, re.S)
                self.assertTrue(
                    any('__mpi_interface_deprecated__' in decl
                        or '__mpi_interface_removed__' in decl
                        for decl in declarations),
                    '%s is pruned from the MPI Forum ABI header as deprecated, '
                    'but mpi.h.in does not mark it deprecated or removed' % name)

    def test_the_non_function_entries_really_are_not_functions(self):
        # Guard the exemption list above: if one of these ever becomes a
        # function declaration, it should be checked like the rest.
        for name in self.NON_FUNCTION_ENTRIES:
            with self.subTest(name=name):
                self.assertNotRegex(self.mpi_h,
                                    r'OMPI_DECLSPEC\s+\w+\s+%s\s*\(' % re.escape(name))


class TestAbiHeaderOmitsDeprecatedFeatures(unittest.TestCase):
    """The generated ABI headers must not declare deprecated features.

    MPI-5.0 section 20.2.1: the standard ABI mpi.h does not include
    features that were deprecated in MPI-3.1 or earlier.
    """

    @staticmethod
    def generate(mangle):
        """Run the real ABI header generator; return its text sans comments."""
        with tempfile.TemporaryDirectory() as tmp:
            output = Path(tmp) / 'mpi.h'
            command = [
                sys.executable, '-B', str(_BINDINGS_DIR / 'c_header.py'),
                '--input', str(_C_TEMPLATE_DIR / 'abi.h.in'),
                '--abi-json', str(_TOP_SRCDIR / 'docs' / 'mpi-standard-abi.json'),
                '--apis-json', str(_TOP_SRCDIR / 'docs' / 'mpi-standard-apis.json'),
                '--pympistd-dir', str(_TOP_SRCDIR / '3rd-party' / 'pympistandard'),
                '--output', str(output),
            ]
            if mangle:
                command.append('--mangle-names')
            subprocess.run(command, check=True)
            text = output.read_text(encoding='utf-8')
        return re.sub(r'/\*.*?\*/', '', text, flags=re.S)

    def test_no_deprecated_names_are_declared(self):
        for mangle in (False, True):
            text = self.generate(mangle)
            # Make sure that the replacements did get emitted, so that this
            # cannot pass merely because the header is empty.
            self.assertIn('MPI_Comm_copy_attr_function', text)
            self.assertIn('MPI_Comm_delete_attr_function', text)
            for name in (consts.DEPRECATED_FUNCTIONS +
                         consts.DEPRECATED_CALLBACK_TYPEDEFS):
                with self.subTest(name=name, mangle=mangle):
                    self.assertNotRegex(
                        text, r'\bP?%s(?:%s)?\b' % (
                            re.escape(name), consts.ABI_INTERNAL_SUFFIX))


class TestTsVariants(unittest.TestCase):
    """The generated Fortran does not depend on TS 29113 support.

    The generated files are distributed, so a build must be able to use
    them whatever its Fortran compiler: procedures with choice buffers come
    in both variants, chosen by OMPI_FORTRAN_HAVE_TS.
    """

    def setUp(self):
        # Without pympistandard, the generator keeps the template's names;
        # do not leave that cached for other tests.
        self.saved_names = fortran._STANDARD_PARAMETER_NAMES
        fortran._STANDARD_PARAMETER_NAMES = None

    def tearDown(self):
        fortran._STANDARD_PARAMETER_NAMES = self.saved_names

    @staticmethod
    def generate(function, template_name, fort_std, lang=None):
        args = argparse.Namespace(prototype_files=[str(_F08_TEMPLATE_DIR / template_name)],
                                  fort_std=fort_std, pympistd_dir=None, lang=lang)
        buf = io.StringIO()
        function(args, util.OutputFile(buf))
        return buf.getvalue()

    def branches(self, text):
        """Return the text of the TS and of the non-TS branches."""
        self.assertEqual(text.count('#if OMPI_FORTRAN_HAVE_TS\n'),
                         text.count('#endif /* OMPI_FORTRAN_HAVE_TS */\n'))
        ts, no_ts = [], []
        for block in text.split('#if OMPI_FORTRAN_HAVE_TS\n')[1:]:
            block = block.split('#endif /* OMPI_FORTRAN_HAVE_TS */\n')[0]
            a, b = block.split('#else\n')
            ts.append(a)
            no_ts.append(b)
        return ''.join(ts), ''.join(no_ts)

    def assertDifferOnlyInNames(self, ts, no_ts, names):
        """Check that the variants are the same once the TS names are
        replaced by the others.

        names maps the TS names to the others.  The #define lines are
        skipped: the profiling rename macros are checked by name, and use
        mpi's TS variant renames the generic name as well as the _FTS one.
        Whitespace is collapsed, as the continuation lines are aligned
        with the name.  The TS variant declares a choice buffer
        TYPE(*), DIMENSION(..), and the other one with the ignore-TKR
        macros, so those declarations are made the same too.
        """
        for ts_name, name in names.items():
            ts = re.sub(r'\b%s\b' % re.escape(ts_name), name, ts)
        ts = ts.replace('TYPE(*),DIMENSION(..)', 'OMPI_F08_IGNORE_TKR_TYPE')

        def normalize(text):
            return [' '.join(line.split()) for line in text.splitlines()
                    if not line.startswith('#define ')
                    and not line.lstrip().startswith('!OMPI_F08_IGNORE_TKR_PREDECL ')]

        self.assertEqual(normalize(ts), normalize(no_ts))

    def test_interfaces_with_buffers(self):
        for fort_std, names in (('f08', {'MPI_Send_f08ts': 'MPI_Send_f08',
                                         'MPI_Send_c_f08ts': 'MPI_Send_c_f08'}),
                                ('f90', {'MPI_Send_FTS': 'MPI_Send'})):
            with self.subTest(fort_std=fort_std):
                text = self.generate(fortran.generate_interface, 'send_ts.c.in', fort_std)
                ts, no_ts = self.branches(text)
                self.assertIn('TYPE(*),DIMENSION(..)', ts)
                self.assertIn('OMPI_F08_IGNORE_TKR_TYPE', no_ts)
                for ts_name, name in names.items():
                    self.assertIn(f'subroutine {ts_name}(', ts)
                    self.assertIn(f'subroutine {name}(', no_ts)
                    self.assertNotIn(ts_name, no_ts)
                    # The profiling rename macros too
                    self.assertIn(f'#define {ts_name} P{ts_name}\n', ts)
                    self.assertIn(f'#define {name} P{name}\n', no_ts)
                self.assertDifferOnlyInNames(ts, no_ts, names)

    def test_mpi_f08_procedures_with_buffers(self):
        names = {'MPI_Send_f08ts': 'MPI_Send_f08', 'MPI_Send_c_f08ts': 'MPI_Send_c_f08'}
        ts, no_ts = self.branches(self.generate(fortran.generate_code, 'send_ts.c.in', 'f08',
                                                lang='fortran'))
        for ts_name, name in names.items():
            self.assertIn(f'subroutine {ts_name}(', ts)
            self.assertIn(f'subroutine {name}(', no_ts)
        self.assertDifferOnlyInNames(ts, no_ts, names)

    def test_undefined_guard_is_an_error(self):
        # An undefined OMPI_FORTRAN_HAVE_TS must not silently select the
        # ignore-TKR variants.
        check = '#if !defined(OMPI_FORTRAN_HAVE_TS)\n#error '
        for fort_std in ('f08', 'f90'):
            with self.subTest(fort_std=fort_std):
                self.assertIn(check, self.generate(fortran.generate_interface,
                                                   'send_ts.c.in', fort_std))
        self.assertIn(check, self.generate(fortran.generate_code, 'send_ts.c.in', 'f08',
                                           lang='fortran'))

    def test_no_buffers_no_variants(self):
        for fort_std in ('f08', 'f90'):
            with self.subTest(fort_std=fort_std):
                text = self.generate(fortran.generate_interface, 'status_get_tag.c.in', fort_std)
                self.assertNotIn('#if OMPI_FORTRAN_HAVE_TS\n', text)

    def test_use_mpi_procedures_are_ts_only(self):
        # Only TS builds compile them, so they need no variants
        text = self.generate(fortran.generate_code, 'send_ts.c.in', 'f90', lang='fortran')
        self.assertNotIn('#if OMPI_FORTRAN_HAVE_TS\n', text)
        self.assertIn('subroutine MPI_Send_FTS(', text)

    def test_c_wrappers_do_not_vary(self):
        for fort_std in ('f08', 'f90'):
            with self.subTest(fort_std=fort_std):
                text = self.generate(fortran.generate_code, 'send_ts.c.in', fort_std, lang='c')
                self.assertNotIn('#if OMPI_FORTRAN_HAVE_TS\n', text)
                self.assertIn('OMPI_CFI_BUFFER *', text)


if __name__ == '__main__':
    unittest.main()
