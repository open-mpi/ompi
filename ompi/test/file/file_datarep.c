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
 * Single-process (no launcher required) test for the named data
 * representations required by MPI-5.0, as selected by MPI_File_set_view.
 *
 * The contents of "internal" are implementation defined.  OMPIO stores it as
 * the native representation, and only converts it like "external32" when
 * heterogeneous support is compiled in, so the bytes asserted below depend on
 * that option.  The spelling the application passed must come back from
 * MPI_File_get_view unchanged.
 *
 * external32 is used as an absolute oracle, via MPI_Pack_external(), rather
 * than as a second thing to agree with: comparing "internal" against
 * "external32" alone would also pass if neither of them converted anything.
 *
 * The multi-element check uses MPI_INT because OMPIO does not yet scale a
 * converted view's extent to the file representation
 * (see MPI_File_get_type_extent).
 */

#include "ompi_config.h"

#include "mpi.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <limits.h>
#include <unistd.h>

/* Running tally of assertions for the test program. */
typedef struct {
    int checks;     /* total assertions made */
    int failures;   /* assertions that failed */
} drep_result_t;

/* A 32-bit pattern that is asymmetric under every byte order we care about,
   so a mis-ordered conversion cannot go unnoticed. */
#define DREP_INT0 0x0badc0de
#define DREP_INT1 0x11223344
#define DREP_LONG 0x01020304L
#if LONG_MAX > 0x7fffffffL
/* The upper half is what makes a 32-bit truncation visible. */
#define DREP_LONG_WIDE 0x0102030405060708L
#else
#define DREP_LONG_WIDE 0x01020304L
#endif

/* Room for the largest expected representation used below. */
#define DREP_MAX_BYTES 32

/* "internal" is stored as the native representation unless heterogeneous
   support is compiled in, so the expected bytes depend on the build. */
#if OPAL_ENABLE_HETEROGENEOUS_SUPPORT
#define DREP_INTERNAL_CONVERTS 1
#else
#define DREP_INTERNAL_CONVERTS 0
#endif

static inline void drep_expect(drep_result_t *res, int condition,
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

static inline void drep_expect_rc(drep_result_t *res, int rc, const char *call)
{
    char errstr[MPI_MAX_ERROR_STRING];
    int len = 0;

    ++res->checks;
    if (MPI_SUCCESS != rc) {
        ++res->failures;
        MPI_Error_string(rc, errstr, &len);
        printf("FAIL: %s returned MPI error %d (%.*s)\n", call, rc, len,
               errstr);
    } else {
        printf("PASS: %s\n", call);
    }
}

/* Assert that 'rc' failed with the given error class. */
static inline void drep_expect_class(drep_result_t *res, int rc,
                                     int expected_class, const char *what)
{
    int eclass = MPI_SUCCESS;

    ++res->checks;
    if (MPI_SUCCESS == rc) {
        ++res->failures;
        printf("FAIL: %s unexpectedly succeeded\n", what);
    } else if (MPI_SUCCESS != MPI_Error_class(rc, &eclass) ||
               expected_class != eclass) {
        ++res->failures;
        printf("FAIL: %s returned error class %d, expected %d\n", what, eclass,
               expected_class);
    } else {
        printf("PASS: %s rejected with error class %d\n", what, expected_class);
    }
}

/*
 * Build a unique scratch filename.  mkstemp() also reserves the name, which
 * keeps concurrent test programs and a stale file from a killed run apart;
 * the file is removed again so that MPI_File_open() creates it fresh.
 */
static inline int drep_make_filename(char *buf, size_t buflen)
{
    const char *dir = getenv("TMPDIR");
    int fd;
    int n;

    if (NULL == dir || '\0' == dir[0]) {
        dir = "/tmp";
    }
    n = snprintf(buf, buflen, "%s/ompio-file-datarep-XXXXXX", dir);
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

/* Read 'len' raw bytes from the file, bypassing MPI-IO. */
static inline int drep_raw_read(const char *path, unsigned char *buf, int len)
{
    FILE *fp;
    size_t got;

    memset(buf, 0, (size_t) len);
    fp = fopen(path, "rb");
    if (NULL == fp) {
        return 0;
    }
    got = fread(buf, 1, (size_t) len, fp);
    fclose(fp);

    return len == (int) got;
}

/* Flush the file and return its size in bytes, -1 if either call fails. */
static inline MPI_Offset drep_size(drep_result_t *res, MPI_File fh)
{
    MPI_Offset size = -1;

    drep_expect_rc(res, MPI_File_sync(fh), "MPI_File_sync");
    drep_expect_rc(res, MPI_File_get_size(fh, &size), "MPI_File_get_size");

    return size;
}

/*
 * The oracle: the external32 encoding of 'count' elements of 'datatype',
 * produced by MPI_Pack_external(), which does not go through OMPIO.  Returns
 * the number of bytes produced, or -1 on error.
 */
static inline int drep_external32(const void *buf, int count,
                                  MPI_Datatype datatype, unsigned char *out,
                                  int outlen)
{
    MPI_Aint size = 0;
    MPI_Aint pos = 0;
    int rc;

    memset(out, 0, (size_t) outlen);
    rc = MPI_Pack_external_size("external32", count, datatype, &size);
    if (MPI_SUCCESS != rc || size > (MPI_Aint) outlen) {
        return -1;
    }
    rc = MPI_Pack_external("external32", buf, count, datatype, out,
                           (MPI_Aint) outlen, &pos);
    if (MPI_SUCCESS != rc || pos != size) {
        return -1;
    }

    return (int) pos;
}

/* Nonzero if all 'len' bytes of 'buf' are zero. */
static inline int drep_all_zero(const unsigned char *buf, int len)
{
    int i;

    for (i = 0; i < len; ++i) {
        if (0 != buf[i]) {
            return 0;
        }
    }

    return 1;
}

/* Ask the file for the view it currently has.  The returned etype and
   filetype are deliberately not freed: OMPIO hands back the predefined
   handle itself (with a retained reference) when the view's datatype is
   predefined, and MPI_Type_free() of a predefined datatype is an error in
   user code. */
static inline int drep_get_view(MPI_File fh, MPI_Offset *disp,
                                MPI_Datatype *etype, MPI_Datatype *filetype,
                                char *datarep)
{
    datarep[0] = '\0';

    return MPI_File_get_view(fh, disp, etype, filetype, datarep);
}

/* Empty the file so that bytes left behind by an earlier view cannot stand in
   for a write that did not happen. */
static inline void drep_truncate(drep_result_t *res, MPI_File fh)
{
    drep_expect_rc(res, MPI_File_set_size(fh, 0), "MPI_File_set_size(fh, 0)");
}

int main(int argc, char *argv[])
{
    drep_result_t res = {0, 0};
    char filename[512];
    char datarep[MPI_MAX_DATAREP_STRING + 1];
    char what[128];
    unsigned char want[DREP_MAX_BYTES];
    unsigned char got[DREP_MAX_BYTES];
    unsigned char memory[DREP_MAX_BYTES];
    MPI_Offset disp = -1;
    MPI_Datatype etype = MPI_DATATYPE_NULL;
    MPI_Datatype filetype = MPI_DATATYPE_NULL;
    int ints[2] = {DREP_INT0, DREP_INT1};
    int back[2] = {0, 0};
    long lvalue = DREP_LONG;
    long back_long = 0;
    MPI_Status status;
    MPI_File fh = MPI_FILE_NULL;
    int oracle, rc;
    MPI_Offset fsize;

    MPI_Init(&argc, &argv);
    if (0 != drep_make_filename(filename, sizeof(filename))) {
        printf("FAIL: cannot create a scratch file: %s\n", strerror(errno));
        MPI_Finalize();
        return 1;
    }

    drep_expect_rc(&res,
                   MPI_File_set_errhandler(MPI_FILE_NULL, MPI_ERRORS_RETURN),
                   "MPI_File_set_errhandler(MPI_FILE_NULL)");

    rc = MPI_File_open(MPI_COMM_SELF, filename,
                       MPI_MODE_CREATE | MPI_MODE_RDWR, MPI_INFO_NULL, &fh);
    drep_expect_rc(&res, rc, "MPI_File_open");
    if (MPI_SUCCESS != rc) {
        MPI_Finalize();
        printf("file_datarep: %d checks, %d failures\n", res.checks,
               res.failures);
        return 1;
    }
    drep_expect_rc(&res, MPI_File_set_errhandler(fh, MPI_ERRORS_RETURN),
                   "MPI_File_set_errhandler(fh)");

    /* ---- "internal": required, and implementation defined ---- */
    drep_expect_rc(&res,
                   MPI_File_set_view(fh, 0, MPI_INT, MPI_INT, "internal",
                                     MPI_INFO_NULL),
                   "MPI_File_set_view(\"internal\")");

    drep_expect_rc(&res,
                   drep_get_view(fh, &disp, &etype, &filetype, datarep),
                   "MPI_File_get_view");
    drep_expect(&res, 0 == strcmp(datarep, "internal") && 0 == disp,
                "MPI_File_get_view reports datarep \"internal\" and disp 0");

    /* Two elements at etype offsets 0 and 1.  Whichever representation is
       used, the pair has to be contiguous and complete. */
    drep_truncate(&res, fh);
    rc = MPI_File_write_at(fh, 0, &ints[0], 1, MPI_INT, &status);
    drep_expect_rc(&res, rc, "MPI_File_write_at through an \"internal\" view");
    rc = MPI_File_write_at(fh, 1, &ints[1], 1, MPI_INT, &status);
    drep_expect_rc(&res, rc, "MPI_File_write_at at offset 1, \"internal\"");

    oracle = drep_external32(ints, 2, MPI_INT, want, sizeof(want));
    drep_expect(&res, oracle > 0, "MPI_Pack_external produced the oracle");
    memcpy(memory, ints, sizeof(ints));
    fsize = drep_size(&res, fh);
    drep_expect(&res, oracle > 0 && fsize == (MPI_Offset) sizeof(ints) &&
                          drep_raw_read(filename, got, (int) fsize) &&
                          0 == memcmp(got,
                                      DREP_INTERNAL_CONVERTS ? want : memory,
                                      (size_t) fsize),
                "\"internal\" stores the representation this build selects");

    rc = MPI_File_read_at(fh, 0, &back[0], 1, MPI_INT, &status);
    drep_expect_rc(&res, rc, "MPI_File_read_at(offset 0)");
    rc = MPI_File_read_at(fh, 1, &back[1], 1, MPI_INT, &status);
    drep_expect_rc(&res, rc, "MPI_File_read_at(offset 1)");
    drep_expect(&res, DREP_INT0 == back[0] && DREP_INT1 == back[1],
                "round trip through an \"internal\" view");

    /* ---- "native": must store the in-memory image, unconverted ---- */
    drep_expect_rc(&res,
                   MPI_File_set_view(fh, 0, MPI_INT, MPI_INT, "native",
                                     MPI_INFO_NULL),
                   "MPI_File_set_view(\"native\")");
    drep_truncate(&res, fh);
    rc = MPI_File_write_at(fh, 0, ints, 2, MPI_INT, &status);
    drep_expect_rc(&res, rc, "MPI_File_write_at through a \"native\" view");
    memcpy(memory, ints, sizeof(ints));
    fsize = drep_size(&res, fh);
    drep_expect(&res, fsize == (MPI_Offset) sizeof(ints) &&
                          drep_raw_read(filename, got, (int) fsize) &&
                          0 == memcmp(got, memory, (size_t) fsize),
                "\"native\" stores the in-memory representation");

    /* ---- "external32" on its own, anchored by the same oracle ---- */
    drep_expect_rc(&res,
                   MPI_File_set_view(fh, 0, MPI_INT, MPI_INT, "external32",
                                     MPI_INFO_NULL),
                   "MPI_File_set_view(\"external32\")");
    drep_truncate(&res, fh);
    rc = MPI_File_write_at(fh, 0, ints, 2, MPI_INT, &status);
    drep_expect_rc(&res, rc,
                   "MPI_File_write_at through an \"external32\" view");
    drep_expect(&res, oracle > 0 && oracle == (int) drep_size(&res, fh) &&
                          drep_raw_read(filename, got, oracle) &&
                          0 == memcmp(got, want, (size_t) oracle),
                "\"external32\" writes exactly the external32 encoding");

    /* ---- MPI_LONG is 4 bytes in external32 and 8 natively on LP64.  Either
       is a valid "internal" representation, and both must round trip. ---- */
    drep_expect_rc(&res,
                   MPI_File_set_view(fh, 0, MPI_LONG, MPI_LONG, "internal",
                                     MPI_INFO_NULL),
                   "MPI_File_set_view(\"internal\") for MPI_LONG");
    drep_truncate(&res, fh);
    rc = MPI_File_write_at(fh, 0, &lvalue, 1, MPI_LONG, &status);
    drep_expect_rc(&res, rc, "MPI_File_write_at(MPI_LONG, \"internal\")");
    oracle = drep_external32(&lvalue, 1, MPI_LONG, want, sizeof(want));
    memcpy(memory, &lvalue, sizeof(lvalue));
    fsize = drep_size(&res, fh);
    if (DREP_INTERNAL_CONVERTS) {
        drep_expect(&res, oracle > 0 && fsize == (MPI_Offset) oracle &&
                              drep_raw_read(filename, got, (int) fsize) &&
                              0 == memcmp(got, want, (size_t) fsize),
                    "\"internal\" converts MPI_LONG like external32 here");
    } else {
        drep_expect(&res, fsize == (MPI_Offset) sizeof(lvalue) &&
                              drep_raw_read(filename, got, (int) fsize) &&
                              0 == memcmp(got, memory, (size_t) fsize),
                    "\"internal\" keeps MPI_LONG native in this build");
    }
    rc = MPI_File_read_at(fh, 0, &back_long, 1, MPI_LONG, &status);
    drep_expect(&res, MPI_SUCCESS == rc && back_long == lvalue,
                "round trip through an \"internal\" view for MPI_LONG");

    /* The same value through "native" keeps the in-memory width and order. */
    drep_expect_rc(&res,
                   MPI_File_set_view(fh, 0, MPI_LONG, MPI_LONG, "native",
                                     MPI_INFO_NULL),
                   "MPI_File_set_view(\"native\") for MPI_LONG");
    drep_truncate(&res, fh);
    rc = MPI_File_write_at(fh, 0, &lvalue, 1, MPI_LONG, &status);
    drep_expect_rc(&res, rc, "MPI_File_write_at(MPI_LONG, \"native\")");
    memcpy(memory, &lvalue, sizeof(lvalue));
    fsize = drep_size(&res, fh);
    drep_expect(&res, fsize == (MPI_Offset) sizeof(lvalue) &&
                          drep_raw_read(filename, got, (int) fsize) &&
                          0 == memcmp(got, memory, (size_t) fsize),
                "\"native\" keeps the in-memory width of MPI_LONG");

    /* With native storage a value whose upper half is set has to survive
       intact; DREP_LONG alone would not notice a 32-bit truncation. */
    if (!DREP_INTERNAL_CONVERTS && sizeof(lvalue) > 4) {
        long wide = DREP_LONG_WIDE;

        drep_expect_rc(&res,
                       MPI_File_set_view(fh, 0, MPI_LONG, MPI_LONG, "internal",
                                         MPI_INFO_NULL),
                       "MPI_File_set_view(\"internal\") for a wide MPI_LONG");
        drep_truncate(&res, fh);
        rc = MPI_File_write_at(fh, 0, &wide, 1, MPI_LONG, &status);
        drep_expect_rc(&res, rc,
                       "MPI_File_write_at(wide MPI_LONG, \"internal\")");
        memcpy(memory, &wide, sizeof(wide));
        fsize = drep_size(&res, fh);
        drep_expect(&res, fsize == (MPI_Offset) sizeof(wide) &&
                              drep_raw_read(filename, got, (int) fsize) &&
                              0 == memcmp(got, memory, (size_t) fsize),
                    "\"internal\" keeps every bit of a wide MPI_LONG");
        rc = MPI_File_read_at(fh, 0, &back_long, 1, MPI_LONG, &status);
        drep_expect(&res, MPI_SUCCESS == rc && back_long == wide,
                    "round trip of the upper half of MPI_LONG");
    }

    /* ---- The upper-case spelling is an Open MPI extension that already
       existed for "native" and "external32"; "internal" must match it, and
       the view must still echo what the application asked for. ---- */
    drep_expect_rc(&res,
                   MPI_File_set_view(fh, 0, MPI_INT, MPI_INT, "INTERNAL",
                                     MPI_INFO_NULL),
                   "MPI_File_set_view(\"INTERNAL\")");
    drep_expect_rc(&res,
                   drep_get_view(fh, &disp, &etype, &filetype, datarep),
                   "MPI_File_get_view (upper case)");
    drep_expect(&res, 0 == strcmp(datarep, "INTERNAL"),
                "MPI_File_get_view reports datarep \"INTERNAL\"");
    drep_truncate(&res, fh);
    oracle = drep_external32(ints, 2, MPI_INT, want, sizeof(want));
    rc = MPI_File_write_at(fh, 0, ints, 2, MPI_INT, &status);
    memcpy(memory, ints, sizeof(ints));
    fsize = drep_size(&res, fh);
    drep_expect(&res, MPI_SUCCESS == rc && oracle > 0 &&
                          fsize == (MPI_Offset) sizeof(ints) &&
                          drep_raw_read(filename, got, (int) fsize) &&
                          0 == memcmp(got,
                                      DREP_INTERNAL_CONVERTS ? want : memory,
                                      (size_t) fsize),
                "\"INTERNAL\" is usable");

    /* ---- Widening the gate must not make it permissive: only the exact
       names are accepted, no case folding and no trimming. ---- */
    {
        static const char *const rejected[] = {
            "internal32", "", "Internal", "internal ", "INTERNAL ", "native2"
        };
        size_t i;

        for (i = 0; i < sizeof(rejected) / sizeof(rejected[0]); ++i) {
            snprintf(what, sizeof(what), "MPI_File_set_view(\"%s\")",
                     rejected[i]);
            rc = MPI_File_set_view(fh, 0, MPI_INT, MPI_INT, rejected[i],
                                   MPI_INFO_NULL);
            drep_expect_class(&res, rc, MPI_ERR_UNSUPPORTED_DATAREP, what);
        }
    }

    /* ---- A rejected set_view must leave the previous view in place.  Use a
       view that cannot be confused with a fresh default: displacement 8 and
       a derived filetype, so a write has to land at byte 8. ---- */
    {
        MPI_Datatype two_ints = MPI_DATATYPE_NULL;
        int tsize = -1;

        drep_expect_rc(&res, MPI_Type_contiguous(2, MPI_INT, &two_ints),
                       "MPI_Type_contiguous");
        drep_expect_rc(&res, MPI_Type_commit(&two_ints), "MPI_Type_commit");

        drep_expect_rc(&res,
                       MPI_File_set_view(fh, 8, MPI_INT, two_ints, "native",
                                         MPI_INFO_NULL),
                       "MPI_File_set_view(disp 8, derived filetype)");

        rc = MPI_File_set_view(fh, 0, MPI_INT, MPI_INT, "notadatarep",
                               MPI_INFO_NULL);
        drep_expect_class(&res, rc, MPI_ERR_UNSUPPORTED_DATAREP,
                          "MPI_File_set_view(\"notadatarep\")");

        rc = drep_get_view(fh, &disp, &etype, &filetype, datarep);
        drep_expect_rc(&res, rc, "MPI_File_get_view (after rejected set_view)");
        if (MPI_SUCCESS == rc) {
            MPI_Type_size(filetype, &tsize);
        }
        drep_expect(&res, (MPI_Offset) 8 == disp && 8 == tsize &&
                              0 == strcmp(datarep, "native"),
                    "a rejected datarep leaves the view alone");

        drep_truncate(&res, fh);
        memcpy(memory, &ints[0], sizeof(ints[0]));
        rc = MPI_File_write_at(fh, 0, &ints[0], 1, MPI_INT, &status);
        drep_expect(&res, MPI_SUCCESS == rc &&
                              drep_raw_read(filename, got,
                                            8 + (int) sizeof(ints[0])) &&
                              drep_all_zero(got, 8) &&
                              0 == memcmp(got + 8, memory, sizeof(ints[0])),
                    "I/O after a rejected datarep still honours disp 8");

        MPI_Type_free(&two_ints);
    }

    drep_expect_rc(&res, MPI_File_close(&fh), "MPI_File_close");
    MPI_File_delete(filename, MPI_INFO_NULL);

    MPI_Finalize();

    printf("file_datarep: %d checks, %d failures\n", res.checks, res.failures);
    return res.failures ? 1 : 0;
}
