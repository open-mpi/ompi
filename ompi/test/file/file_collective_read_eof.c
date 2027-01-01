/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Bhavya Bajaj.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 *
 * Single-process test for the status count reported by the blocking
 * collective reads (MPI_File_read_all / MPI_File_read_at_all) when the
 * request extends past end of file (Open MPI issue #14015).
 *
 * MPI guarantees that the amount of data read is less than the amount
 * requested only at end of file, and that the status count reports the
 * amount actually transferred.  OMPIO used to report the requested byte
 * count on the collective read path instead, hiding EOF from programs
 * that rely on the short read to detect it.
 */

#include "ompi_config.h"

#include "mpi.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <unistd.h>

#define FILE_BYTES 10
#define REQ_BYTES  100
#define FULL_BYTES 64

typedef struct {
    int checks;
    int failures;
} eof_result_t;

static inline void eof_expect(eof_result_t *res, int condition,
                              const char *what)
{
    ++res->checks;
    if (!condition) {
        ++res->failures;
        printf("FAIL: %s\n", what);
    } else {
        printf("PASS: %s\n", what);
    }
}

static inline void eof_expect_rc(eof_result_t *res, int rc, const char *what)
{
    ++res->checks;
    if (MPI_SUCCESS != rc) {
        int eclass = 0;

        MPI_Error_class(rc, &eclass);
        ++res->failures;
        printf("FAIL: %s (error class %d)\n", what, eclass);
    } else {
        printf("PASS: %s\n", what);
    }
}

/*
 * Reserve a unique scratch filename, then remove it so MPI_File_open()
 * creates it fresh.
 */
static inline int eof_make_filename(char *buf, size_t buflen)
{
    const char *dir = getenv("TMPDIR");
    int fd;
    int n;

    if (NULL == dir || '\0' == dir[0]) {
        dir = "/tmp";
    }
    n = snprintf(buf, buflen, "%s/ompio-file-read-eof-XXXXXX", dir);
    if (n < 0 || (size_t) n >= buflen) {
        return -1;
    }
    fd = mkstemp(buf);
    if (fd < 0) {
        return -1;
    }
    close(fd);
    unlink(buf);

    return 0;
}

int main(int argc, char **argv)
{
    eof_result_t res = {0, 0};
    char filename[256];
    char small[FILE_BYTES];
    char full[FULL_BYTES];
    char buf[REQ_BYTES];
    MPI_Status status;
    MPI_File fh = MPI_FILE_NULL;
    int count;
    int i;

    (void) argc;
    (void) argv;

    MPI_Init(&argc, &argv);

    if (0 != eof_make_filename(filename, sizeof(filename))) {
        printf("FAIL: cannot create a scratch file: %s\n", strerror(errno));
        MPI_Finalize();
        return 1;
    }

    eof_expect_rc(&res,
                  MPI_File_set_errhandler(MPI_FILE_NULL, MPI_ERRORS_RETURN),
                  "MPI_File_set_errhandler(MPI_FILE_NULL)");

    for (i = 0; i < FILE_BYTES; i++) {
        small[i] = (char) i;
    }
    for (i = 0; i < FULL_BYTES; i++) {
        full[i] = (char) (i + 1);
    }

    /* Create a file that is shorter than the collective read request. */
    eof_expect_rc(&res,
                  MPI_File_open(MPI_COMM_SELF, filename,
                                MPI_MODE_CREATE | MPI_MODE_RDWR, MPI_INFO_NULL,
                                &fh),
                  "MPI_File_open (create)");
    if (MPI_FILE_NULL == fh) {
        MPI_Finalize();
        printf("file_collective_read_eof: %d checks, %d failures\n",
               res.checks, res.failures);
        return 1;
    }
    eof_expect_rc(&res, MPI_File_set_errhandler(fh, MPI_ERRORS_RETURN),
                  "MPI_File_set_errhandler(fh)");
    eof_expect_rc(&res, MPI_File_set_size(fh, FILE_BYTES),
                  "MPI_File_set_size");
    eof_expect_rc(&res,
                  MPI_File_write_at(fh, 0, small, FILE_BYTES, MPI_BYTE,
                                    &status),
                  "MPI_File_write_at");
    eof_expect_rc(&res, MPI_File_close(&fh), "MPI_File_close (writer)");

    eof_expect_rc(&res,
                  MPI_File_open(MPI_COMM_SELF, filename, MPI_MODE_RDONLY,
                                MPI_INFO_NULL, &fh),
                  "MPI_File_open (reader)");
    if (MPI_FILE_NULL == fh) {
        MPI_Finalize();
        printf("file_collective_read_eof: %d checks, %d failures\n",
               res.checks, res.failures);
        return 1;
    }
    eof_expect_rc(&res, MPI_File_set_errhandler(fh, MPI_ERRORS_RETURN),
                  "MPI_File_set_errhandler(fh reader)");

    /* Collective read-at-all past EOF reports only the bytes present. */
    memset(buf, 0, sizeof(buf));
    count = -1;
    eof_expect_rc(&res,
                  MPI_File_read_at_all(fh, 0, buf, REQ_BYTES, MPI_BYTE,
                                       &status),
                  "MPI_File_read_at_all past EOF");
    eof_expect_rc(&res, MPI_Get_count(&status, MPI_BYTE, &count),
                  "MPI_Get_count(read_at_all)");
    eof_expect(&res, FILE_BYTES == count,
               "MPI_File_read_at_all status reports the short count");
    eof_expect(&res, 0 == memcmp(buf, small, FILE_BYTES),
               "MPI_File_read_at_all delivered the bytes in the file");

    /* Collective read-all at the start of the file does the same. */
    memset(buf, 0, sizeof(buf));
    count = -1;
    eof_expect_rc(&res,
                  MPI_File_read_all(fh, buf, REQ_BYTES, MPI_BYTE, &status),
                  "MPI_File_read_all past EOF");
    eof_expect_rc(&res, MPI_Get_count(&status, MPI_BYTE, &count),
                  "MPI_Get_count(read_all)");
    eof_expect(&res, FILE_BYTES == count,
               "MPI_File_read_all status reports the short count");
    eof_expect(&res, 0 == memcmp(buf, small, FILE_BYTES),
               "MPI_File_read_all delivered the bytes in the file");

    /* A read starting inside the file reports only the remaining bytes. */
    count = -1;
    eof_expect_rc(&res,
                  MPI_File_read_at_all(fh, 4, buf, REQ_BYTES, MPI_BYTE,
                                       &status),
                  "MPI_File_read_at_all inside file past EOF");
    eof_expect_rc(&res, MPI_Get_count(&status, MPI_BYTE, &count),
                  "MPI_Get_count(read_at_all inside file)");
    eof_expect(&res, FILE_BYTES - 4 == count,
               "partial-offset collective read reports the short count");

    /* A read that fits entirely in the file still reports the full count. */
    eof_expect_rc(&res, MPI_File_close(&fh), "MPI_File_close (reader)");
    eof_expect_rc(&res,
                  MPI_File_open(MPI_COMM_SELF, filename,
                                MPI_MODE_CREATE | MPI_MODE_RDWR, MPI_INFO_NULL,
                                &fh),
                  "MPI_File_open (rewrite)");
    if (MPI_FILE_NULL != fh) {
        eof_expect_rc(&res, MPI_File_set_errhandler(fh, MPI_ERRORS_RETURN),
                      "MPI_File_set_errhandler(fh rewrite)");
        eof_expect_rc(&res, MPI_File_set_size(fh, FULL_BYTES),
                      "MPI_File_set_size (full)");
        eof_expect_rc(&res,
                      MPI_File_write_at(fh, 0, full, FULL_BYTES, MPI_BYTE,
                                        &status),
                      "MPI_File_write_at (full)");
        eof_expect_rc(&res,
                      MPI_File_set_view(fh, 0, MPI_BYTE, MPI_BYTE, "native",
                                        MPI_INFO_NULL),
                      "MPI_File_set_view (native)");
        eof_expect_rc(&res,
                      MPI_File_seek(fh, 0, MPI_SEEK_SET),
                      "MPI_File_seek");
        memset(buf, 0, sizeof(buf));
        count = -1;
        eof_expect_rc(&res,
                      MPI_File_read_all(fh, buf, FULL_BYTES, MPI_BYTE,
                                        &status),
                      "MPI_File_read_all within EOF");
        eof_expect_rc(&res, MPI_Get_count(&status, MPI_BYTE, &count),
                      "MPI_Get_count(read_all full)");
        eof_expect(&res, FULL_BYTES == count,
                   "collective read within EOF reports the requested count");
        eof_expect(&res, 0 == memcmp(buf, full, FULL_BYTES),
                   "collective read within EOF returned the file contents");
        eof_expect_rc(&res, MPI_File_close(&fh), "MPI_File_close (full)");
    }

    MPI_File_delete(filename, MPI_INFO_NULL);
    MPI_Finalize();

    printf("file_collective_read_eof: %d checks, %d failures\n",
           res.checks, res.failures);
    return res.failures ? 1 : 0;
}
