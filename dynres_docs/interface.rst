Interface
=========

Constants
---------

``MPI_PSETOP_NULL``, ``MPI_PSETOP_ADD``, ``MPI_PSETOP_SUB``, ``MPI_PSETOP_REPLACE``,
``MPI_PSETOP_MALLEABLE``, ``MPI_PSETOP_GROW``, ``MPI_PSETOP_SHRINK``, ``MPI_PSETOP_UNION``,
``MPI_PSETOP_DIFFERENCE``, ``MPI_PSETOP_INTERSECTION``, ``MPI_PSETOP_SPLIT``,
``MPI_PSETOP_CANCEL``, ``MPI_PSETOP_UPDATE``. ``MPI_MAX_PSET_NAME_LEN``.

PSet info keys (``MPI_Session_get_pset_info``): ``mpi_dyn`` (this process was started by a
set operation), ``mpi_primary`` (designated process of the PSet), ``mpi_included`` (this
process is in the PSet), ``mpi_size``.

Set-operation parameters (``MPI_Info`` passed with the request): ``mpi_num_procs_add``,
``mpi_num_procs_sub`` and any key the resource manager understands (e.g. DynRM's ``model``,
``generator_key``).

v2a API
-------

.. code-block:: c

   int MPI_Session_dyn_v2a_psetop(MPI_Session session, int *op, char **input_sets, int ninput,
                                  char ***output_sets, int *noutput, MPI_Info info);
   int MPI_Session_dyn_v2a_psetop_nb(/* same */, MPI_Request *request);

Request operation ``*op`` on the input PSets. On return ``*op`` is the operation that was
executed (``MPI_PSETOP_NULL`` if none; a resource manager may change it) and
``output_sets`` the resulting PSets (allocated; free them).

.. code-block:: c

   int MPI_Session_dyn_v2a_query_psetop(MPI_Session session, char *coll_pset, char *input_pset,
                                        int *type, char ***output_psets, int *noutput);
   int MPI_Session_dyn_v2a_query_psetop_nb(/* same */, MPI_Request *req);

Collectively over ``coll_pset``: the pending or executed operation involving ``input_pset``.

.. code-block:: c

   int MPI_Session_dyn_finalize_psetop(MPI_Session session, char *pset_name);

Mark the operation that created/changed ``pset_name`` as complete (called by one process
after the new communicator exists); afterwards the next operation can be requested.

v2b API
-------

The v2b variant describes one or several operations in a handle:
``MPI_Session_dyn_v2b_rc_handle_create``/``_free``, ``_rc_handle_add_op``,
``_rc_handle_add_pset_info``, ``_rc_handle_get_num_ops``, ``_get_op_type``,
``_get_num_output``, ``_get_output_pset``, and ``MPI_Session_dyn_v2b_psetop[_nb]``,
``MPI_Session_dyn_v2b_query_psetop[_nb]``.

PSets and PSet data
-------------------

.. code-block:: c

   int MPI_Session_get_num_psets(MPI_Session, MPI_Info, int *npset_names);
   int MPI_Session_get_nth_pset(MPI_Session, MPI_Info, int n, int *len, char *pset_name);
   int MPI_Session_get_pset_info(MPI_Session, const char *pset_name, MPI_Info *info_used);
   int MPI_Session_set_pset_data(MPI_Session, const char *pset_name, MPI_Info info_used);
   int MPI_Session_get_pset_data(MPI_Session, char *coll_pset_name, char *pset_name,
                                 char **keys, int nkeys, int wait, MPI_Info *info_used);
   int MPI_Session_get_pset_data_nb(/* same */, MPI_Request *req);

``set_pset_data`` publishes key/value pairs in a PSet (e.g. the new main PSet name for added
processes); ``get_pset_data`` looks them up (``wait != 0``: block until available).

The Fortran bindings (``mpif.h``, ``use mpi``) have the same names and constants.
