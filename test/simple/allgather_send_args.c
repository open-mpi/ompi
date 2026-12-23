/* SPDX-License-Identifier: BSD-3-Clause-Open-MPI */
/*
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 */

/*
 * Collective calls whose send arguments do not describe the message in the
 * same way as the receive arguments, or not in the same way on all
 * processes.  MPI allows all of them.  They used to hang, crash or return
 * wrong data.
 *
 * Run with 4 or 8 processes on one node, e.g. mpirun -np 4, once without
 * arguments and once with "rules".  With other process counts, on several
 * nodes or without coll/tuned, some or all tests also passed before the
 * fixes, and gather and scatter only failed with the rules.  The alltoall
 * tests also exercise other components, e.g. coll/acoll with an odd number
 * of processes, or coll/monitoring.  The recv_types test needs coll/han on
 * several nodes, with processes mapped by node and
 * --mca coll_han_use_allgather_algorithm simple.  A call that hangs is
 * stopped after 60 seconds.
 *
 *   allgather_send_args [<name>]         use the default decisions
 *   allgather_send_args rules [<name>]   use the decisions of coll/tuned that
 *                                        read a rules file, which the test
 *                                        writes itself
 *
 * where <name> selects a single test.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "mpi.h"

/* The first rule that matches is used.  Each limit lies between the size of
 * the message and the one computed from arguments that are not significant or
 * differ between processes, so a process that uses those picks the other
 * algorithm. */
#define RULE(coll, limit, large, small)                                  \
    "\"" coll "\": [{\"comm_size_min\": 1, \"rules\": ["                   \
    "{\"msg_size_min\": " limit ", \"alg\": \"" large "\"}, "              \
    "{\"msg_size_min\": 0, \"alg\": \"" small "\"}]}]"

static const char rules[] =
    "{\"rule_file_version\": 3, \"module\": \"tuned\", \"collectives\": {"
    RULE("allgather", "2048", "direct-messaging", "ring") ", "
    RULE("allgatherv", "40000", "ring", "sparbit") ", "
    RULE("gather", "4096", "binomial", "basic_linear") ", "
    RULE("scatter", "4096", "binomial", "basic_linear") ", "
    RULE("alltoall", "2048", "pairwise", "linear") "}}\n";

static int rank, size, nfail = 0;

/* Write the rules to a file and select them.  Call it before MPI_Init. */
static void use_rules(char *filename)
{
    int fd = mkstemp(filename);

    if (-1 == fd || (ssize_t) strlen(rules) != write(fd, rules, strlen(rules))) {
        perror(filename);
        exit(1);
    }
    close(fd);
    setenv("OMPI_MCA_coll_tuned_use_dynamic_rules", "1", 1);
    setenv("OMPI_MCA_coll_tuned_dynamic_rules_filename", filename, 1);
}

static int *new_recvbuf(int n)
{
    int *buf = malloc((size_t) n * size * sizeof(int));
    for (int i = 0; i < n * size; ++i) {
        buf[i] = -1;
    }
    return buf;
}

static int *new_sendbuf(int n)
{
    int *buf = malloc(n * sizeof(int));
    for (int i = 0; i < n; ++i) {
        buf[i] = rank * n + i;
    }
    return buf;
}

/* Report whether any process found bad data */
static void report(const char *name, int bad)
{
    int total;

    MPI_Allreduce(&bad, &total, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%s: %s\n", (0 == total) ? "PASS" : "FAIL", name);
    }
    nfail += (0 != total);
}

/* The count ints of buf must be first, first + 1, ... */
static void check(const char *name, const int *buf, int first, int count)
{
    int bad = 0;

    for (int i = 0; i < count; ++i) {
        bad += (first + i != buf[i]);
    }
    report(name, bad);
}

/* Fill buf with the n ints that this process sends to each process */
static void fill_alltoall(int *buf, int n)
{
    for (int i = 0; i < n * size; ++i) {
        buf[i] = rank * size * n + i;
    }
}

/* Block j of buf must hold the n ints that process j sent to this process */
static void check_alltoall(const char *name, const int *buf, int n)
{
    int bad = 0;

    for (int j = 0; j < size; ++j) {
        for (int i = 0; i < n; ++i) {
            bad += (j * size * n + rank * n + i != buf[j * n + i]);
        }
    }
    report(name, bad);
}

/* Send 2n MPI_INT and receive them as n pairs: the send and receive counts
 * differ, although all processes make the same call. */
static void test_pairs(void)
{
    const int n = 524288;
    int *sendbuf = new_sendbuf(n), *recvbuf = new_recvbuf(n);
    MPI_Datatype pair;

    MPI_Type_contiguous(2, MPI_INT, &pair);
    MPI_Type_commit(&pair);
    MPI_Allgather(sendbuf, n, MPI_INT, recvbuf, n / 2, pair, MPI_COMM_WORLD);
    MPI_Type_free(&pair);
    check("pairs", recvbuf, 0, n * size);
    free(sendbuf);
    free(recvbuf);
}

/* The send count and datatype are ignored with MPI_IN_PLACE, so they may
 * have any value. */
static void test_in_place(void)
{
    const int n = 1024;
    int *recvbuf = new_recvbuf(n);

    for (int i = 0; i < n; ++i) {
        recvbuf[rank * n + i] = rank * n + i;
    }
    MPI_Allgather(MPI_IN_PLACE, (0 == rank) ? n : 0,
                  (0 == rank) ? MPI_INT : MPI_DATATYPE_NULL, recvbuf, n,
                  MPI_INT, MPI_COMM_WORLD);
    check("in_place", recvbuf, 0, n * size);
    free(recvbuf);
}

/* Process 0 describes its n ints as one element of a contiguous datatype. */
static void test_types(void)
{
    const int n = 100;
    int *sendbuf = new_sendbuf(n), *recvbuf = new_recvbuf(n);
    int *counts = malloc(size * sizeof(int)), *displs = malloc(size * sizeof(int));
    MPI_Datatype block;

    for (int i = 0; i < size; ++i) {
        counts[i] = n;
        displs[i] = i * n;
    }
    MPI_Type_contiguous(n, MPI_INT, &block);
    MPI_Type_commit(&block);
    MPI_Allgatherv(sendbuf, (0 == rank) ? 1 : n, (0 == rank) ? block : MPI_INT,
                   recvbuf, counts, displs, MPI_INT, MPI_COMM_WORLD);
    MPI_Type_free(&block);
    check("types", recvbuf, 0, n * size);
    free(sendbuf);
    free(recvbuf);
    free(counts);
    free(displs);
}

/* The processes receive the same data with different datatypes: process 0
 * as one block of n ints, process 1 as n ints spaced out in memory, and the
 * others as n MPI_INT. */
static void test_recv_types(void)
{
    const int n = 262144;
    int *sendbuf = new_sendbuf(n), *recvbuf = malloc(2 * (size_t) n * size * sizeof(int));
    int count = n, stride = 1, bad = 0;
    MPI_Datatype block, spaced, type = MPI_INT;

    MPI_Type_contiguous(n, MPI_INT, &block);
    MPI_Type_commit(&block);
    MPI_Type_create_resized(MPI_INT, 0, 2 * sizeof(int), &spaced);
    MPI_Type_commit(&spaced);
    if (0 == rank) {
        type = block;
        count = 1;
    } else if (1 == rank) {
        type = spaced;
        stride = 2;
    }
    MPI_Allgather(sendbuf, n, MPI_INT, recvbuf, count, type, MPI_COMM_WORLD);
    MPI_Type_free(&block);
    MPI_Type_free(&spaced);
    for (int i = 0; i < n * size; ++i) {
        bad += (i != recvbuf[stride * i]);
    }
    report("recv_types", bad);
    free(sendbuf);
    free(recvbuf);
}

/* The send count and datatype are ignored at a root with MPI_IN_PLACE. */
static void test_gather(void)
{
    const int n = 1000;
    int *sendbuf = new_sendbuf(n), *recvbuf = new_recvbuf(n);

    if (0 == rank) {
        memcpy(recvbuf, sendbuf, n * sizeof(int));
        MPI_Gather(MPI_IN_PLACE, 0, MPI_DATATYPE_NULL, recvbuf, n, MPI_INT, 0,
                   MPI_COMM_WORLD);
    } else {
        MPI_Gather(sendbuf, n, MPI_INT, NULL, 0, MPI_DATATYPE_NULL, 0,
                   MPI_COMM_WORLD);
    }
    check("gather", recvbuf, 0, (0 == rank) ? n * size : 0);
    free(sendbuf);
    free(recvbuf);
}

/* The send arguments are ignored on all processes but the root. */
static void test_scatter(void)
{
    const int n = 1000;
    int *sendbuf = new_recvbuf(n), *recvbuf = new_recvbuf(n);

    for (int i = 0; i < n * size; ++i) {
        sendbuf[i] = i;
    }
    if (0 == rank) {
        MPI_Scatter(sendbuf, n, MPI_INT, recvbuf, n, MPI_INT, 0, MPI_COMM_WORLD);
    } else {
        MPI_Scatter(NULL, 0, MPI_DATATYPE_NULL, recvbuf, n, MPI_INT, 0,
                    MPI_COMM_WORLD);
    }
    check("scatter", recvbuf, rank * n, n);
    free(sendbuf);
    free(recvbuf);
}

/* The send count and datatype are ignored with MPI_IN_PLACE, so they may
 * have any value. */
static void test_alltoall(void)
{
    const int n = 1024;
    int *recvbuf = new_recvbuf(n);

    fill_alltoall(recvbuf, n);
    MPI_Alltoall(MPI_IN_PLACE, (0 == rank) ? 7 * n : 0,
                 (0 == rank) ? MPI_INT : MPI_DATATYPE_NULL, recvbuf, n, MPI_INT,
                 MPI_COMM_WORLD);
    check_alltoall("alltoall", recvbuf, n);
    free(recvbuf);
}

/* Same as test_alltoall, with the nonblocking call. */
static void test_ialltoall(void)
{
    const int n = 1024;
    int *recvbuf = new_recvbuf(n);
    MPI_Request req;

    fill_alltoall(recvbuf, n);
    MPI_Ialltoall(MPI_IN_PLACE, (0 == rank) ? 7 * n : 0,
                  (0 == rank) ? MPI_INT : MPI_DATATYPE_NULL, recvbuf, n, MPI_INT,
                  MPI_COMM_WORLD, &req);
    MPI_Wait(&req, MPI_STATUS_IGNORE);
    check_alltoall("ialltoall", recvbuf, n);
    free(recvbuf);
}

/* The send counts, displacements and datatypes are ignored with
 * MPI_IN_PLACE, so the arrays may be NULL. */
static void test_alltoallv(void)
{
    const int n = 100;
    int *recvbuf = new_recvbuf(n);
    int *counts = malloc(size * sizeof(int)), *displs = malloc(size * sizeof(int));

    for (int i = 0; i < size; ++i) {
        counts[i] = n;
        displs[i] = i * n;
    }
    fill_alltoall(recvbuf, n);
    MPI_Alltoallv(MPI_IN_PLACE, NULL, NULL, MPI_DATATYPE_NULL, recvbuf, counts,
                  displs, MPI_INT, MPI_COMM_WORLD);
    check_alltoall("alltoallv", recvbuf, n);
    free(recvbuf);
    free(counts);
    free(displs);
}

/* Same as test_alltoallv, with MPI_Alltoallw. */
static void test_alltoallw(void)
{
    const int n = 100;
    int *recvbuf = new_recvbuf(n);
    int *counts = malloc(size * sizeof(int)), *displs = malloc(size * sizeof(int));
    MPI_Datatype *types = malloc(size * sizeof(MPI_Datatype));

    for (int i = 0; i < size; ++i) {
        counts[i] = n;
        displs[i] = i * n * (int) sizeof(int);
        types[i] = MPI_INT;
    }
    fill_alltoall(recvbuf, n);
    MPI_Alltoallw(MPI_IN_PLACE, NULL, NULL, NULL, recvbuf, counts, displs, types,
                  MPI_COMM_WORLD);
    check_alltoall("alltoallw", recvbuf, n);
    free(recvbuf);
    free(counts);
    free(displs);
    free(types);
}

/* Process 0 describes no data as one element of an empty datatype, the
 * others as 0 MPI_INT.  All must return without exchanging anything. */
static void test_empty(void)
{
    const int n = 4;
    int sendbuf[4] = {0, 0, 0, 0}, *recvbuf = new_recvbuf(n), bad = 0;
    int *counts = malloc(size * sizeof(int)), *displs = calloc(size, sizeof(int));
    int count = (0 == rank) ? 1 : 0;
    MPI_Datatype empty, type;
    MPI_Request req;

    MPI_Type_contiguous(0, MPI_INT, &empty);
    MPI_Type_commit(&empty);
    type = (0 == rank) ? empty : MPI_INT;
    for (int i = 0; i < size; ++i) {
        counts[i] = count;
    }
    MPI_Allgather(sendbuf, count, type, recvbuf, count, type, MPI_COMM_WORLD);
    MPI_Allgatherv(sendbuf, count, type, recvbuf, counts, displs, type, MPI_COMM_WORLD);
    MPI_Gather(sendbuf, count, type, recvbuf, count, type, 0, MPI_COMM_WORLD);
    MPI_Scatter(recvbuf, count, type, sendbuf, count, type, 0, MPI_COMM_WORLD);
    MPI_Ialltoall(MPI_IN_PLACE, 0, MPI_DATATYPE_NULL, recvbuf, count, type,
                  MPI_COMM_WORLD, &req);
    MPI_Wait(&req, MPI_STATUS_IGNORE);
    MPI_Type_free(&empty);
    for (int i = 0; i < n * size; ++i) {
        bad += (-1 != recvbuf[i]);
    }
    for (int i = 0; i < n; ++i) {
        bad += (0 != sendbuf[i]);
    }
    report("empty", bad);
    free(recvbuf);
    free(counts);
    free(displs);
}

int main(int argc, char *argv[])
{
    const char *only = (argc > 1) ? argv[1] : NULL;
    char filename[] = "/tmp/allgather_send_args_XXXXXX";
    int with_rules = (NULL != only && 0 == strcmp(only, "rules"));
    const struct {
        const char *name;
        void (*fn)(void);
    } tests[] = {{"pairs", test_pairs}, {"in_place", test_in_place}, {"types", test_types},
                 {"recv_types", test_recv_types},
                 {"gather", test_gather}, {"scatter", test_scatter},
                 {"alltoall", test_alltoall}, {"ialltoall", test_ialltoall},
                 {"alltoallv", test_alltoallv}, {"alltoallw", test_alltoallw},
                 {"empty", test_empty}};

    if (with_rules) {
        use_rules(filename);
        only = (argc > 2) ? argv[2] : NULL;
    }
    MPI_Init(&argc, &argv);
    if (with_rules) {
        unlink(filename);
    }
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    for (size_t i = 0; i < sizeof(tests) / sizeof(tests[0]); ++i) {
        if (NULL == only || 0 == strcmp(only, tests[i].name)) {
            alarm(60);
            tests[i].fn();
            alarm(0);
        }
    }

    MPI_Finalize();
    return (0 == nfail) ? 0 : 1;
}
