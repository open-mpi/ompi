/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Technical University of Munich. All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 */

/**
 * Dynamic Processes with Process Sets (DPP)
 *
 * Extensions of the MPI Sessions interface that let an application change
 * the processes it runs on by operations on process sets (PSetOps), and
 * exchange data between processes that do not share a communicator:
 *
 *   - MPI_Session_Ipsetop: the application states that it supports a PSetOp
 *     (e.g. MPI_PSETOP_GROW of its process set) together with optimization
 *     information; the resource manager decides if and when to carry it out,
 *     and the request completes with the output process sets. It is a
 *     PMIx_Allocation_request(PMIX_ALLOC_SETOP).
 *   - MPI_Dict_*: dictionaries of key-value pairs, PMIx_Publish/_Lookup/
 *     _Unpublish of data tagged with the name of the dictionary
 *     (PMIX_PSET_NAME; "pset://<name>" is the dictionary of a process set).
 *   - MPI_Session_get_pset_info reports "mpi_dyn" (the processes were
 *     launched by a PSetOp) and "mpi_alias" (the global name of
 *     mpi://WORLD).
 */

#ifndef OMPI_INSTANCE_DPP_H
#define OMPI_INSTANCE_DPP_H

#include "ompi_config.h"

#include "opal/mca/pmix/pmix-internal.h"

#include "ompi/info/info.h"
#include "ompi/instance/instance.h"
#include "ompi/request/request.h"

/* DPP is built (--enable-dpp) and the PMIx has the PSetOp interfaces;
 * otherwise only stubs are built. At run time, mpi_dpp turns it off. */
#if OMPI_ENABLE_DPP && defined(PMIX_ALLOC_SETOP) && defined(PMIX_PSETOP_TYPE) && \
    defined(PMIX_QUERY_PSET_SOURCE_OP)
#define OMPI_HAVE_DPP 1
#else
#define OMPI_HAVE_DPP 0
#endif

/* set up and tear down with the instance (needs PMIx) */
int ompi_instance_dpp_init (void);
void ompi_instance_dpp_finalize (void);

/* add the DPP keys of a process set to the info of MPI_Session_get_pset_info */
int ompi_instance_dpp_pset_info (const char *pset_name, opal_info_t *info);

/* MPI_Session_Ipsetop; with fortran the output is a Fortran string (blank
 * padded, not terminated) */
int ompi_instance_ipsetop (ompi_instance_t *instance, int *pset_op, const char *input_psets,
                           ompi_info_t *col_info, char *output_psets, int output_size,
                           bool fortran, ompi_request_t **request);

/* dictionaries */
int ompi_dict_create (const char *dictname, ompi_info_t *info);
int ompi_dict_remove (const char *dictname);
int ompi_dict_data_publish (const char *dictname, ompi_info_t *keys_values, ompi_info_t *info);
/* with request == NULL it blocks; the non-blocking lookup waits for all keys */
int ompi_dict_data_lookup (const char *dictname, ompi_info_t *keys_values, ompi_info_t *info,
                           ompi_request_t **request);
int ompi_dict_data_unpublish (const char *dictname, ompi_info_t *keys);

#endif /* OMPI_INSTANCE_DPP_H */
