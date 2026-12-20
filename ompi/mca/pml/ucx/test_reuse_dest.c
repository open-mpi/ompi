/*
 * Copyright (c) 2026      NVIDIA CORPORATION & AFFILIATES. All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 */

#include "ompi_config.h"
#include "pml_ucx_detect.h"

#include <mpi.h>
#include <stdio.h>

int main(void)
{
    static const mca_pml_ucx_reuse_result_t results[2][2] = {
        {PML_UCX_REUSE_UNKNOWN, PML_UCX_REUSE_ALLTOALL},
        {PML_UCX_REUSE_CANDIDATE, PML_UCX_REUSE_MIXED},
    };

    /* Keep the imports in the executable without calling MPI. */
    /* Isend by itself must not qualify, even without any all-to-all imports. */
    int (*volatile isend)(const void *, int, MPI_Datatype, int, int, MPI_Comm,
                          MPI_Request *) = MPI_Isend;
    (void) isend;
#if TEST_REUSE_P2P
    int (*volatile irecv)(void *, int, MPI_Datatype, int, int, MPI_Comm,
                          MPI_Request *) = PMPI_Irecv;
    int (*volatile waitall)(int, MPI_Request *, MPI_Status *) = MPI_Waitall;
    (void) irecv;
    (void) waitall;
#endif
#if TEST_REUSE_ALLTOALL
    int (*volatile ialltoallv)(const void *, const int *, const int *, MPI_Datatype,
                               void *, const int *, const int *, MPI_Datatype, MPI_Comm,
                               MPI_Request *) = PMPI_Ialltoallv;
    (void) ialltoallv;
#endif

    mca_pml_ucx_reuse_result_t expected = results[TEST_REUSE_P2P][TEST_REUSE_ALLTOALL];
    mca_pml_ucx_reuse_result_t actual = mca_pml_ucx_detect_reuse_dest();
    if (expected != actual) {
        fprintf(stderr, "Expected reuse result %d, got %d\n", (int) expected, (int) actual);
        return 1;
    }
    return 0;
}
