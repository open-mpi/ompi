/*
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 *
 * One rank cannot create its shared memory segment, so it does not use
 * the sm BTL and publishes nothing for it.  The other rank has to notice
 * that once the modex has completed, and reach its peer over another BTL.
 * If it takes the missing data for data that is still on its way, its
 * first send is retried forever.
 *
 * Rank 1 loses its segment by pointing the sm backing directory, before
 * MPI_Init, at a directory that does not exist.  That is an MCA
 * parameter of this one process, so the rank comes from the environment,
 * and the test only works under a launcher.
 *
 * Run this with the default transports: with the sm BTL alone there is
 * nothing to fall back to.
 */

#include <mpi.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char *argv[])
{
    const char *env_rank = getenv("OMPI_COMM_WORLD_RANK");
    int rank, size, sum = -1;

    if (NULL == env_rank) {
        fprintf(stderr, "ERROR: OMPI_COMM_WORLD_RANK is unset; run this under mpirun\n");
        return 1;
    }
    if (1 == atoi(env_rank)) {
        setenv("OMPI_MCA_btl_sm_backing_directory", "/nonexistent/sm_missing_segment", 1);
    }

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    if (2 != size) {
        if (0 == rank) {
            fprintf(stderr, "ERROR: this test requires exactly 2 ranks\n");
        }
        MPI_Abort(MPI_COMM_WORLD, 1);
        return 1;
    }

    /* Traffic in both directions between the rank with a segment and the
     * rank without one. */
    MPI_Allreduce(&rank, &sum, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (1 != sum) {
        fprintf(stderr, "ERROR: rank %d got sum %d, expected 1\n", rank, sum);
        MPI_Abort(MPI_COMM_WORLD, 1);
        return 1;
    }

    if (0 == rank) {
        printf("sm missing segment: PASSED\n");
    }

    MPI_Finalize();
    return 0;
}
