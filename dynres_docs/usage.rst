Usage example
=============

Grow the job by 4 processes once (simplified from
`miniapps <https://gitlab.inria.fr/dynres/applications/miniapps>`_
``examples/dyn_mpi_session_minimal_add.cpp``):

.. code-block:: c

   MPI_Session session; MPI_Group group; MPI_Comm comm; MPI_Info info;
   char main_pset[MPI_MAX_PSET_NAME_LEN] = "mpi://WORLD", val[8];
   char *keys[] = { "main_pset" }, **out = NULL;
   int flag, dynamic, op, nout;

   MPI_Session_init(MPI_INFO_NULL, MPI_ERRORS_ARE_FATAL, &session);
   MPI_Session_get_pset_info(session, main_pset, &info);
   MPI_Info_get(info, "mpi_dyn", 7, val, &flag);
   dynamic = flag && 0 == strcmp(val, "True");
   MPI_Info_free(&info);

   if (dynamic) {   /* started by the grow: read the name of the new main PSet */
       MPI_Session_get_pset_data(session, main_pset, main_pset, keys, 1, 1, &info);
       MPI_Info_get(info, "main_pset", MPI_MAX_PSET_NAME_LEN - 1, main_pset, &flag);
       MPI_Info_free(&info);
   } else {
       int rank;
       MPI_Group_from_session_pset(session, main_pset, &group);
       MPI_Comm_create_from_group(group, "example", MPI_INFO_NULL, MPI_ERRORS_RETURN, &comm);
       MPI_Comm_rank(comm, &rank);
       if (rank == 0) {
           op = MPI_PSETOP_GROW;
           MPI_Info_create(&info);
           MPI_Info_set(info, "mpi_num_procs_add", "4");
           char *in[] = { main_pset };
           MPI_Session_dyn_v2a_psetop(session, &op, in, 1, &out, &nout, info);
           MPI_Info_free(&info);
           /* out[0]: the added processes, out[1]: the new main PSet */
           MPI_Info_create(&info);
           MPI_Info_set(info, "main_pset", out[1]);
           MPI_Session_set_pset_data(session, out[0], info);
           MPI_Info_free(&info);
       }
       MPI_Session_dyn_v2a_query_psetop(session, main_pset, main_pset, &op, &out, &nout);
       MPI_Session_get_pset_data(session, main_pset, out[0], keys, 1, 1, &info);
       MPI_Info_get(info, "main_pset", MPI_MAX_PSET_NAME_LEN - 1, main_pset, &flag);
       MPI_Info_free(&info);
       MPI_Comm_disconnect(&comm);
       MPI_Group_free(&group);
   }

   /* everybody: communicator over the new main PSet */
   MPI_Group_from_session_pset(session, main_pset, &group);
   MPI_Comm_create_from_group(group, "example", MPI_INFO_NULL, MPI_ERRORS_RETURN, &comm);
   if (!dynamic) { int r; MPI_Comm_rank(comm, &r); if (r == 0) MPI_Session_dyn_finalize_psetop(session, main_pset); }
   /* ... work on comm ... */
   MPI_Comm_disconnect(&comm);
   MPI_Session_finalize(&session);

.. code-block:: console

   $ mpicc -o grow grow.c
   $ mpirun -np 4 --host n1:4,n2:4 ./grow

For a library that hides this protocol (callbacks for data redistribution), see
`dyn_psets <https://gitlab.inria.fr/dynres/applications/dyn_psets>`_.
