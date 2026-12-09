Installation
============

Installing with DynPkgs
-----------------------

`DynPkgs <https://gitlab.inria.fr/dynres/dyn-procs/dyn_procs_setup>`_ installs the DynRes
OpenPMIx, PRRTE and Open MPI together, e.g. with the core environment:

.. code-block:: console

   mpiuser@n1:~$ dynpkgs env_install dpp_core
   mpiuser@n1:~$ source /opt/hpc/build/dynpkgs/backend/install/dynpkgs/envs.sh dpp_core --load --export

or only this package: ``dynpkgs pkg_install ompi``. The build runs in
``/opt/hpc/build/ompi`` and installs to ``/opt/hpc/install/ompi``. ``--sanitize``
(package ``ompi_asan``) builds with AddressSanitizer, ``--enable-debug`` a debug build,
``--version=<tag>`` the commits of a published version manifest.

Manual installation
-------------------

Build OpenPMIx, then PRRTE, then Open MPI, all from the DynRes repositories (branch
``main``). Requirements: autotools, flex, a C compiler (and Fortran for Open MPI), hwloc
and libevent development packages.

.. code-block:: console

   $ git clone --recursive https://gitlab.inria.fr/dynres/dyn-procs/ompi.git
   $ cd ompi
   $ ./autogen.pl
   $ ./configure --prefix=$HOME/opt/ompi --with-pmix=$HOME/opt/pmix --with-prrte=$HOME/opt/prrte --with-ucx=no \
         --disable-werror --with-hwloc=/usr --with-libevent=/usr
   $ make -j && make install

Put ``$HOME/opt/ompi/bin`` on ``PATH`` and ``$HOME/opt/ompi/lib`` on
``LD_LIBRARY_PATH``, on every node (PRRTE starts its daemons over ssh).

DynPkgs also raises ``MPI_MAX_INFO_VAL`` to 10000 in the generated ``ompi/include/mpi.h``
after configure, because PSet names and info values can be long:

.. code-block:: console

   $ sed -i 's|define MPI_MAX_INFO_VAL[[:space:]]*OPAL_MAX_INFO_VAL|define MPI_MAX_INFO_VAL         10000|' ompi/include/mpi.h
