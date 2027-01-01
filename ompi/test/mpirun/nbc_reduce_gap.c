/*
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 *
 * Nonblocking and persistent reductions of a datatype whose data does not
 * start at the buffer address, such as one field of an array of structs.
 * The collectives allocate temporary buffers for the data alone, so they
 * have to take the true lower bound off the address they use.  If they do
 * not, they write past the end of the buffer.
 *
 * With a small gap such a write may hit memory that nobody checks.  Here
 * the data starts 1 TiB after the buffer address, where nothing is mapped,
 * so the process crashes.  Only the data itself is allocated.
 *
 * Every other double is left out, so that the type is not contiguous.
 * Otherwise a transport may send straight from the buffer address.
 *
 * Run it with two, three and four ranks.  With two, large messages use the
 * chain algorithm.  With more, the default algorithm starts with an extra
 * step if the number of ranks is not a power of two.
 */

#include <mpi.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

/* 1 TiB */
#define GAP ((MPI_Aint) 1 << 40)

/* doubles per element of the datatype, of which the first one is used */
#define STRIDE 2

static int rank, size, errors = 0;
static MPI_Datatype gap_type;
static MPI_Op gap_sum;

/* the data of a buffer, and the buffer address for some data */
static double *data_of(void *buf)
{
    return (double *) ((uintptr_t) buf + GAP);
}

static void *buffer_of(double *data)
{
    return (void *) ((uintptr_t) data - GAP);
}

static void sum(void *in, void *inout, int *len, MPI_Datatype *type)
{
    const double *a = data_of(in);
    double *b = data_of(inout);

    (void) type;
    for (int i = 0; i < *len; ++i) {
        b[STRIDE * i] += a[STRIDE * i];
    }
}

static void check(const char *name, int count, int root, int in_place, int persistent, int all)
{
    const size_t bytes = count * STRIDE * sizeof(double);
    double *s = malloc(bytes), *r = malloc(bytes);
    const void *sendbuf = (in_place && (all || rank == root)) ? MPI_IN_PLACE : buffer_of(s);
    void *recvbuf = buffer_of(r);
    MPI_Request req;

    if (NULL == s || NULL == r) {
        fprintf(stderr, "ERROR: rank %d is out of memory\n", rank);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    if (persistent && all) {
        MPI_Allreduce_init(sendbuf, recvbuf, count, gap_type, gap_sum, MPI_COMM_WORLD, MPI_INFO_NULL,
                           &req);
    } else if (persistent) {
        MPI_Reduce_init(sendbuf, recvbuf, count, gap_type, gap_sum, root, MPI_COMM_WORLD, MPI_INFO_NULL,
                        &req);
    }

    /* start a persistent request twice, as it keeps its temporary buffer */
    for (int round = 0; round <= persistent; ++round) {
        for (int i = 0; i < count; ++i) {
            s[STRIDE * i] = (rank + 1) * (i + 1);
            r[STRIDE * i] = in_place ? s[STRIDE * i] : -1;
        }

        if (persistent) {
            MPI_Start(&req);
        } else if (all) {
            MPI_Iallreduce(sendbuf, recvbuf, count, gap_type, gap_sum, MPI_COMM_WORLD, &req);
        } else {
            MPI_Ireduce(sendbuf, recvbuf, count, gap_type, gap_sum, root, MPI_COMM_WORLD, &req);
        }
        MPI_Wait(&req, MPI_STATUS_IGNORE);

        for (int i = 0; (all || rank == root) && i < count; ++i) {
            const double expected = size * (size + 1) / 2 * (i + 1);
            if (r[STRIDE * i] != expected) {
                fprintf(stderr, "ERROR: %s%s, count %d, root %d: element %d is %g, expected %g\n",
                        name, in_place ? " in place" : "", count, root, i, r[STRIDE * i],
                        expected);
                ++errors;
                break;
            }
        }
    }

    if (persistent) {
        MPI_Request_free(&req);
    }
    free(s);
    free(r);
}

int main(int argc, char *argv[])
{
    static const int counts[] = {1, 16, 1000, 10000};
    MPI_Aint gap = GAP;
    MPI_Datatype field;
    int total;

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    MPI_Type_create_hindexed_block(1, 1, &gap, MPI_DOUBLE, &field);
    MPI_Type_create_resized(field, 0, STRIDE * sizeof(double), &gap_type);
    MPI_Type_commit(&gap_type);
    MPI_Op_create(sum, 1, &gap_sum);

    for (size_t c = 0; c < sizeof(counts) / sizeof(counts[0]); ++c) {
        for (int in_place = 0; in_place < 2; ++in_place) {
            for (int root = 0; root < size; ++root) {
                check("MPI_Ireduce", counts[c], root, in_place, 0, 0);
                check("MPI_Reduce_init", counts[c], root, in_place, 1, 0);
            }
            check("MPI_Iallreduce", counts[c], 0, in_place, 0, 1);
            check("MPI_Allreduce_init", counts[c], 0, in_place, 1, 1);
        }
    }

    MPI_Allreduce(&errors, &total, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank && 0 == total) {
        printf("nonblocking reduce with a gap: PASSED (%d ranks)\n", size);
    }

    MPI_Op_free(&gap_sum);
    MPI_Type_free(&gap_type);
    MPI_Type_free(&field);
    MPI_Finalize();
    return 0 == total ? 0 : 1;
}
