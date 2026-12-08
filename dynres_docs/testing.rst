Tests run by CI
===============

Pushes to ``main`` and merge requests trigger the
`DynRes CI <https://gitlab.inria.fr/dynres/dynres-cicd>`_ (``.gitlab-ci.yml``) with this
repository's commit; all other packages are taken at their current tips. The CI installs the
``dpp_core`` DynPkgs environment (OpenPMIx, PRRTE, Open MPI, mpi4py, the MPI test
applications, DynRM, dyn_psets, timestamps and the DynRM examples) in an 8-node Docker
cluster and runs the ``mpi_tests`` and ``dyn_rm_examples_tests`` suites:

``mpi_tests``
   * Sanity checks of the build and install directories, ``mpirun``/``prun``/``mpicc``
     versions, an MPI hello world on 4 processes.
   * The dynamic MPI Sessions tests of
     `miniapps <https://gitlab.inria.fr/dynres/applications/miniapps>`_: for the v2a and v2b
     APIs, blocking and non-blocking, and the Fortran bindings, incremental and step grow and
     shrink on 4 and on 8 nodes; grow and shrink within one node (shared memory); the mpi4py
     v2a tests. Each run is validated against the expected sequence of process counts.

``dyn_rm_examples_tests``
   Six runs of the `DynRM examples <https://gitlab.inria.fr/dynres/applications/dynrm_examples>`_:
   a growing job with one and with several PRRTE instances, and two job mixes (one also with
   EASY backfilling), all driven by DynRM through PMIx.

To run the same locally after ``dynpkgs env_install dpp_core``:

.. code-block:: console

   mpiuser@n1:/opt/hpc/build/dynpkgs/backend/install/dynpkgs$ ./test.sh mpi_tests
   mpiuser@n1:/opt/hpc/build/dynpkgs/backend/install/dynpkgs$ ./test.sh dyn_rm_examples

The logs are kept as the ``dynpkgs_output`` artifact of the CI job.
