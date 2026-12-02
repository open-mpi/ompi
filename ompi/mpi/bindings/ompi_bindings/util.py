# Copyright (c) 2024-2026 Triad National Security, LLC. All rights
#                         reserved.
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
#
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
"""Utility code for OMPI binding generation."""
import textwrap

from ompi_bindings import consts


class OutputFile:
    """Output file of script."""

    def __init__(self, fp):
        self.fp = fp

    def dump(self, *pargs, **kwargs):
        print(*pargs, **kwargs, file=self.fp)


def prepare_text(text):
    """Prepare text to be output, removing extra lines and whitespace."""
    text = textwrap.dedent(text)
    lines = text.split('\n')
    out_lines = []
    new_lines = 0
    for line in lines:
        line = line.rstrip()
        # Only allow one blank line
        if not line:
            new_lines += 1
        else:
            new_lines = 0
        if new_lines > 1:
            continue
        out_lines.append(line)
    return '\n'.join(line for line in lines if line.strip())


class BindingError(Exception):
    """Thrown when a binding error is encountered."""


def validate_allowed_keys(keys, req_keys, type_name, param_name):
    """Validate allowed keys for a type, raising an error on failure."""
    missing_keys = [key for key in req_keys if key not in keys]
    invalid_keys = [key for key in keys if key not in req_keys]
    init_message = f'Param {param_name} with type {type_name}'
    if missing_keys and invalid_keys:
        raise BindingError(f'{init_message} has missing keys ({missing_keys}) and invalid keys ({invalid_keys})')
    elif missing_keys:
        raise BindingError(f'{init_message} has missing keys: {missing_keys}')
    elif invalid_keys:
        raise BindingError(f'{init_message} has invalid keys: {invalid_keys}')


def ext_api_func_name(fn_name, bigcount=False):
    """Produce the external MPI API function name."""
    suffix = '_c' if bigcount else ''
    return f'MPI_{fn_name.capitalize()}{suffix}'


def ext_api_func_name_profile(fn_name, bigcount=False):
    """Produce the external PMPI API function name."""
    return f'P{ext_api_func_name(fn_name, bigcount)}'


def fortran_name(fn_name, bigcount=False, needs_ts=False, gen_f90=False):
    """Produce the final f08 name from base_name. See section 19.2 of MPI 4.1 standard."""
    name = ''
    if gen_f90 == False:
        suffix = '_c' if bigcount else ''
        ts = 'ts' if needs_ts else ''
        name = f'MPI_{fn_name.capitalize()}{suffix}_f08{ts}'
    else:
        ts = '_FTS' if needs_ts else ''
        name = f'MPI_{fn_name.capitalize()}{ts}'
    return name

def fortran_generic_interface_name(fn_name, bigcount=False):
    """Produce the generic interface name from the base_name."""
    suffix = '_c' if bigcount else ''
    return f'MPI_{fn_name.capitalize()}{suffix}'

def break_param_lines_fortran(start, params, end):
    """Break parameters for a fortran call onto multiple lines.

    This is often necessary to avoid going over the max line length of 132
    characters.
    """
    if len(params) == 0:
        return [f'{start}{end}']
    if len(params) == 1:
        result_lines = [f'{start}{params[0]}{end}']
        return result_lines    
    indent = len(start) * ' '
    lines = [f'{start}{params[0]},']
    for param in params[1:-1]:
        lines.append(f'{indent}{param},')
    last_line = f'{indent}{params[-1]}{end}'
    max_len = max(len(line) for line in lines)
    max_len = max(max_len, len(last_line))
    result_lines = []
    for line in lines:
        spaces = (max_len - len(line) + 1) * ' '
        result_lines.append(f'{line}{spaces}&')
    result_lines.append(last_line)
    return result_lines


def break_use_lines_fortran(indent, mod, names, max_len=132):
    """Break a Fortran use statement onto multiple lines.

    The names are packed greedily; each continued line ends with ' &' and
    the continuation lines are aligned under the first name.  This keeps
    every line within max_len, the free-form limit of older gfortran.
    """
    head = f'{indent}use :: {mod}, only: '
    cont = ' ' * len(head)
    lines = []
    line = head
    count = 0
    for i, name in enumerate(names):
        item = name if i == len(names) - 1 else f'{name},'
        sep = ' ' if count > 0 else ''
        # Reserve two columns for the ' &' a continued line needs.
        if count > 0 and len(line) + len(sep) + len(item) > max_len - 2:
            lines.append(f'{line} &')
            line = cont
            sep = ''
        line = f'{line}{sep}{item}'
        count += 1
    lines.append(line)
    return lines


def indent_lines(lines, tab, start=0):
    """Crude pretty-printing function."""
    new_lines = []
    indent_count = start
    for line in lines:
        # is this a pragma line, if so do not indent
        if (line and line[0] == '#'):
            new_lines.append(f'{line}')
        else:
            # Closing bracket
            if '}' in line:
                indent_count -= 1

            prefix = indent_count * tab
            new_lines.append(f'{prefix}{line}')

            # Opening bracket
            if '{' in line:
                indent_count += 1
    return new_lines


# Prefix configuration mapping
MPI_PREFIX_MAP = {
    'mpi': {'prefix': 'MPI', 'capitalize': True},
    'mpit': {'prefix': 'MPI_T', 'capitalize': False},
    'mpix': {'prefix': 'MPIX', 'capitalize': True},
}

def mpi_fn_name_from_base_fn_name(name, prefix_type='mpi'):
    """Convert from a base name to the appropriate MPI function name.

    Args:
        name: Base function name
        prefix_type: One of 'mpi', 'mpit', or 'mpix' (default: 'mpi')

    Returns:
        Fully qualified MPI function name

    Examples:
        >>> mpi_fn_name_from_base_fn_name('init', 'mpi')
        'MPI_Init'
        >>> mpi_fn_name_from_base_fn_name('pvar_get_num', 'mpit')
        'MPI_T_pvar_get_num'
        >>> mpi_fn_name_from_base_fn_name('comm_agree', 'mpix')
        'MPIX_Comm_agree'
    """
    if prefix_type not in MPI_PREFIX_MAP:
        raise ValueError(f"Unknown prefix_type: {prefix_type}. "
                        f"Must be one of {list(MPI_PREFIX_MAP.keys())}")

    config = MPI_PREFIX_MAP[prefix_type]
    base = name.capitalize() if config['capitalize'] else name
    return f"{config['prefix']}_{base}"

# Keep old functions as deprecated wrappers for backward compatibility
def mpit_fn_name_from_base_fn_name(name):
    """DEPRECATED: Use mpi_fn_name_from_base_fn_name(name, 'mpit') instead."""
    return mpi_fn_name_from_base_fn_name(name, 'mpit')

def mpix_fn_name_from_base_fn_name(name):
    """DEPRECATED: Use mpi_fn_name_from_base_fn_name(name, 'mpix') instead."""
    return mpi_fn_name_from_base_fn_name(name, 'mpix')

def abi_internal_name(extname):
    """Convert from the ABI external name to an internal name.

    Used to avoid conflicts with existing MPI names.  This is the only
    place the suffix should be applied; the ABI header generator
    (c_header.py) uses consts.ABI_INTERNAL_SUFFIX for the cases where it
    has to build the name by pattern substitution rather than from a
    plain name.
    """
    return f'{extname}{consts.ABI_INTERNAL_SUFFIX}'


BIGCOUNT_TYPE_NAMES = [
    'COUNT',
    'COUNT_ARRAY',
    'COUNT_ARRAY_OUT',
    'DISP',
    'DISP_ARRAY',
    'DISP_OUT',
    'COUNT_INOUT',
    'COUNT_OUT',
    'AINT_COUNT',
    'AINT_COUNT_ARRAY',
    'AINT_COUNT_OUT',
    'AINT_COUNT_INOUT',
    'INT_AINT_OUT',
    'USER_FUNCTION',
    'DATAREP_CONVERSION_FUNCTION',
    # Fortran name of DATAREP_CONVERSION_FUNCTION
    'DATAREP_CONVERSION_FN',
]

def prototype_has_bigcount(prototype):
    """Should this prototype have a bigcount version?"""
    return any(param.type_name in BIGCOUNT_TYPE_NAMES for param in prototype.params)

# Callback types whose bigcount version differs only in the procedure's
# interface (e.g. MPI_User_function_c).
BIGCOUNT_PROCEDURE_TYPE_NAMES = [
    'USER_FUNCTION',
    'DATAREP_CONVERSION_FUNCTION',
    'DATAREP_CONVERSION_FN',
]

def prototype_bigcount_is_separate(prototype):
    """Does the Fortran bigcount version need its own generic interface?

    When the only bigcount arguments are procedures, a generic interface
    cannot tell the two versions apart, so the standard names the bigcount
    one explicitly (MPI_Op_create_c, MPI_Register_datarep_c) instead of
    overloading the regular name as it does for, e.g., MPI_Send.
    """
    bigcount_types = [param.type_name for param in prototype.params
                      if param.type_name in BIGCOUNT_TYPE_NAMES]
    return (len(bigcount_types) > 0 and
            all(name in BIGCOUNT_PROCEDURE_TYPE_NAMES for name in bigcount_types))

# Types whose bigcount version only changes INTEGER(KIND=MPI_ADDRESS_KIND)
# to INTEGER(KIND=MPI_COUNT_KIND).
BIGCOUNT_AINT_TYPE_NAMES = [
    'AINT_COUNT',
    'AINT_COUNT_ARRAY',
    'AINT_COUNT_OUT',
    'AINT_COUNT_INOUT',
]

# Fortran preprocessor condition for MPI_COUNT_KIND and MPI_ADDRESS_KIND
# being different kinds (see configure-fortran-output.h).
DISTINCT_COUNT_ADDRESS_KINDS = 'OMPI_MPI_COUNT_KIND != OMPI_MPI_ADDRESS_KIND'

# Fortran preprocessor condition for the mpi_types module (TYPE(MPI_Status)
# for the use mpi module) being built (see configure-fortran-output.h).
HAVE_MPI_TYPES_MODULE = 'OMPI_FORTRAN_HAVE_TYPE_MPI_STATUS'

def prototype_bigcount_needs_distinct_kinds(prototype):
    """Does the Fortran bigcount version only exist if MPI_COUNT_KIND and
    MPI_ADDRESS_KIND are different?

    When the only bigcount arguments are INTEGER(KIND=MPI_ADDRESS_KIND) in
    the regular version (e.g. MPI_Type_get_extent), the two versions have
    the same type signature if the kinds are the same, and then the
    standard says the _c specific procedure is not provided.
    """
    bigcount_types = [param.type_name for param in prototype.params
                      if param.type_name in BIGCOUNT_TYPE_NAMES]
    return (len(bigcount_types) > 0 and
            all(name in BIGCOUNT_AINT_TYPE_NAMES for name in bigcount_types))

BUFFER_TYPE_NAMES = [
    'BUFFER',
    'BUFFER_ASYNC',
    'BUFFER_OUT',
    'BUFFER_ASYNC_OUT',
]

def prototype_has_buffers(prototype):
    """Does the prototype have buffer arguments?"""
    if any(param.type_name in BUFFER_TYPE_NAMES for param in prototype.params):
        return True
    else:
        return False

# Return types of the Fortran templates for subroutines: VOID gives an
# ierror argument, and VOID_NO_IERROR is for the few subroutines that the
# standard defines without one (e.g. MPI_F_sync_reg).  Any other return
# type makes the procedure a function returning that type, without an
# ierror argument (e.g. MPI_Aint_add).
IERROR_RETURN_TYPE_NAME = 'VOID'
NO_IERROR_RETURN_TYPE_NAME = 'VOID_NO_IERROR'

def prototype_is_function(prototype):
    """Is the Fortran procedure a function rather than a subroutine?"""
    return prototype.return_type.type_name not in (IERROR_RETURN_TYPE_NAME,
                                                   NO_IERROR_RETURN_TYPE_NAME)

def prototype_has_ierror(prototype):
    """Does the Fortran procedure have an ierror argument?"""
    return prototype.return_type.type_name == IERROR_RETURN_TYPE_NAME

USER_CALLBACK_NAMES = [
    'COMM_COPY_ATTR_FUNCTION',
    'COMM_DELETE_ATTR_FUNCTION',
    'TYPE_COPY_ATTR_FUNCTION',
    'TYPE_DELETE_ATTR_FUNCTION',
    'WIN_COPY_ATTR_FUNCTION',
    'WIN_DELETE_ATTR_FUNCTION',
    'GREQUEST_QUERY_FUNCTION',
    'GREQUEST_FREE_FUNCTION',
    'GREQUEST_CANCEL_FUNCTION',
]

def prototype_needs_callback_wrappers(prototype):
    """Should this prototype need a callback wrappers"""
    return any(param.type_name in USER_CALLBACK_NAMES for param in prototype.params)

def abi_tmp_name(name):
    """Generate standardized tmp name for a supplied name"""
    return f'{name}_tmp'
