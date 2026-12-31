/* SPDX-License-Identifier: BSD-3-Clause-Open-MPI */
#include <mpi.h>
#include <stdio.h>

int main(int argc, char **argv)
{
    MPI_Offset value = -1;
    MPI_Offset maximum = 5;
    MPI_Offset minimum = 5;

    MPI_Init(&argc, &argv);
    MPI_Reduce_local(&value, &maximum, 1, MPI_OFFSET, MPI_MAX);
    MPI_Reduce_local(&value, &minimum, 1, MPI_OFFSET, MPI_MIN);
    if (maximum != 5 || minimum != -1) {
        fprintf(stderr, "MPI_OFFSET reductions returned max=%lld min=%lld\n",
                (long long)maximum, (long long)minimum);
        MPI_Finalize();
        return 1;
    }
    MPI_Finalize();
    return 0;
}
