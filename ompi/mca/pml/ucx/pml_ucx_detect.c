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

#if OMPI_PML_UCX_HAVE_LIBELF
#include <fcntl.h>
#include <gelf.h>
#include <libelf.h>
#include <limits.h>
#include <string.h>
#include <unistd.h>

/* Match the regular and large-count C bindings. */
static bool pml_ucx_match_import(const char *name, const char *operation)
{
    size_t len = strlen(operation);

    return 0 == strncmp(name, operation, len)
           && ('\0' == name[len] || 0 == strcmp(name + len, "_c"));
}

static bool pml_ucx_is_alltoall(const char *name)
{
    static const char *const operations[] = {
        "Alltoall", "Alltoallv", "Alltoallw",
        "Ialltoall", "Ialltoallv", "Ialltoallw",
        "Alltoall_init", "Alltoallv_init", "Alltoallw_init",
        "Neighbor_alltoall", "Neighbor_alltoallv", "Neighbor_alltoallw",
        "Ineighbor_alltoall", "Ineighbor_alltoallv", "Ineighbor_alltoallw",
        "Neighbor_alltoall_init", "Neighbor_alltoallv_init", "Neighbor_alltoallw_init",
    };

    for (size_t i = 0; i < sizeof(operations) / sizeof(operations[0]); ++i) {
        if (pml_ucx_match_import(name, operations[i])) {
            return true;
        }
    }
    return false;
}

static mca_pml_ucx_reuse_result_t pml_ucx_scan_imports(Elf *elf)
{
    bool isend = false, irecv = false, waitall = false, alltoall = false;
    size_t nsections, entsize = gelf_fsize(elf, ELF_T_SYM, 1, EV_CURRENT);

    if (0 == entsize || 0 != elf_getshdrnum(elf, &nsections)) {
        return PML_UCX_REUSE_UNKNOWN;
    }

    for (size_t i = 1; i < nsections; ++i) {
        Elf_Scn *section = elf_getscn(elf, i);
        GElf_Shdr header;
        if (NULL == section || NULL == gelf_getshdr(section, &header)) {
            return PML_UCX_REUSE_UNKNOWN;
        }
        if (SHT_DYNSYM != header.sh_type) {
            continue;
        }

        Elf_Data *data = elf_getdata(section, NULL);
        if (NULL == data || NULL == data->d_buf || 0 == data->d_size
            || data->d_size != header.sh_size || entsize != header.sh_entsize
            || 0 != data->d_size % entsize || data->d_size / entsize > INT_MAX) {
            return PML_UCX_REUSE_UNKNOWN;
        }

        int count = (int) (data->d_size / entsize);
        for (int j = 0; j < count; ++j) {
            GElf_Sym symbol;
            if (NULL == gelf_getsym(data, j, &symbol)) {
                return PML_UCX_REUSE_UNKNOWN;
            }
            if (SHN_UNDEF != symbol.st_shndx) {
                continue;
            }

            const char *name = elf_strptr(elf, header.sh_link, symbol.st_name);
            if (NULL == name) {
                return PML_UCX_REUSE_UNKNOWN;
            }
            if ('P' == *name) {
                ++name; /* PMPI profiling interface */
            }
            if (0 != strncmp(name, "MPI_", 4)) {
                continue;
            }
            name += 4;
            if (pml_ucx_match_import(name, "Isend")) {
                isend = true;
            } else if (pml_ucx_match_import(name, "Irecv")) {
                irecv = true;
            } else if (0 == strcmp(name, "Waitall")) {
                waitall = true;
            } else if (pml_ucx_is_alltoall(name)) {
                alltoall = true;
            }
        }
    }

    /* Imports give no information about the destinations used at runtime. */
    if (isend && irecv && waitall) {
        return alltoall ? PML_UCX_REUSE_MIXED : PML_UCX_REUSE_CANDIDATE;
    }
    return alltoall ? PML_UCX_REUSE_ALLTOALL : PML_UCX_REUSE_UNKNOWN;
}
#endif

mca_pml_ucx_reuse_result_t mca_pml_ucx_detect_reuse_dest(void)
{
    mca_pml_ucx_reuse_result_t result = PML_UCX_REUSE_UNKNOWN;

#if OMPI_PML_UCX_HAVE_LIBELF
    if (EV_NONE == elf_version(EV_CURRENT)) {
        return PML_UCX_REUSE_UNKNOWN;
    }

    int fd = open("/proc/self/exe", O_RDONLY | O_CLOEXEC);
    if (fd < 0) {
        return PML_UCX_REUSE_UNKNOWN;
    }

    Elf *elf = elf_begin(fd, ELF_C_READ, NULL);
    if (NULL != elf) {
        if (ELF_K_ELF == elf_kind(elf)) {
            result = pml_ucx_scan_imports(elf);
        }
        if (0 != elf_end(elf)) {
            result = PML_UCX_REUSE_UNKNOWN;
        }
    }
    if (0 != close(fd)) {
        return PML_UCX_REUSE_UNKNOWN;
    }
#endif
    return result;
}
