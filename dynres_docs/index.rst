DynRes Open MPI
===============

The DynRes fork of `Open MPI <https://www.open-mpi.org>`_ with the MPI side of *Dynamic
Processes with PSets* (DPP): MPI Sessions functions to request set operations on process
sets (grow, shrink, replace, split, …), to query and finalize them, and to exchange data
within PSets. Applications use them to change their number of processes at runtime, under
the control of the runtime (PRRTE) or a resource manager
(`DynRM <https://gitlab.inria.fr/dynres/dyn-procs/dyn_rm>`_). C, C++ and Fortran bindings
are provided; Python bindings are in the DynRes
`mpi4py <https://gitlab.inria.fr/dynres/dyn-procs/mpi4py>`_.

For Open MPI itself see the upstream documentation in ``docs/``.

**Source code:** `dynres/dyn-procs/ompi <https://gitlab.inria.fr/dynres/dyn-procs/ompi>`_

.. toctree::
   :maxdepth: 2
   :caption: Contents:

   installation
   interface
   usage
   testing
