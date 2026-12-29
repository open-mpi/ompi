/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2007 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2005 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2014-2018 Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2018-2019 Intel, Inc.  All rights reserved.
 *
 * Copyright (c) 2018-2026 Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * Copyright (c) 2020-2023 Triad National Security, LLC. All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"

#include "opal/util/argv.h"
#include "opal/util/printf.h"

#include "opal/mca/accelerator/accelerator.h"
#include "opal/mca/btl/base/base.h"
#include "opal/mca/btl/btl.h"
#include "opal/mca/common/ofi/common_ofi.h"
#include "opal/mca/hwloc/base/base.h"

#include <limits.h>
#include <string.h>

#include "btl_ofi.h"
#include "btl_ofi_endpoint.h"
#include "btl_ofi_frag.h"
#include "btl_ofi_rdma.h"

#define MCA_BTL_OFI_ONE_SIDED_REQUIRED_CAPS (FI_RMA | FI_ATOMIC)
#define MCA_BTL_OFI_TWO_SIDED_REQUIRED_CAPS (FI_MSG)

#define MCA_BTL_OFI_REQUESTED_MR_MODE (FI_MR_ALLOCATED | FI_MR_PROV_KEY | FI_MR_VIRT_ADDR | FI_MR_ENDPOINT)

/**
 * FI_MR_BASIC (1<<0) and FI_MR_SCALABLE (1<<1) are deprecated
 * since Libfabric 1.5 and the symbols will get removed in
 * future Libfabric 2.x versions. Use the internal mode bits
 * for backward compatibilities without breaking compilation
 * with newer libfabric.
 */
#define MCA_BTL_OFI_MR_BASIC    (1 << 0)
#define MCA_BTL_OFI_MR_SCALABLE (1 << 1)

static char *ofi_progress_mode;
static bool disable_sep;
static int mca_btl_ofi_init_device(struct fi_info *info);

/* Whether the node has GPUs, from the PCI devices in the hwloc topology rather than from
 * the accelerator runtime, whose answer depends on CUDA_VISIBLE_DEVICES and so can differ
 * between processes on one node. */
static bool mca_btl_ofi_node_has_gpus(void)
{
    static int has_gpus = -1;

    if (0 > has_gpus) {
        has_gpus = 0;
        if (0 <= opal_hwloc_base_get_topology() && NULL != opal_hwloc_topology) {
            hwloc_obj_t obj = NULL;

            while (NULL != (obj = hwloc_get_next_pcidev(opal_hwloc_topology, obj))) {
                /* display controller (PCI base class 0x03) from NVIDIA or AMD */
                if (0x03 == (obj->attr->pcidev.class_id >> 8)
                    && (0x10de == obj->attr->pcidev.vendor_id
                        || 0x1002 == obj->attr->pcidev.vendor_id)) {
                    has_gpus = 1;
                    break;
                }
            }
        }
    }
    return 1 == has_gpus;
}

/* qsort comparator for an array of domain name strings */
static int domain_name_compare(const void *a, const void *b)
{
    return strcmp(*(const char *const *) a, *(const char *const *) b);
}

/* A NIC (libfabric domain) this process may open, and where it sits in the PCI topology.
 * Used to sort the candidate NICs so that the NICs under one PCI root complex are next to each
 * other, in the same order on every process of the node, so that each process can take its NICs
 * from one root complex (see mca_btl_ofi_component_init()). */
typedef struct {
    /* libfabric domain name of the NIC (domain_attr->name of its fi_info) */
    const char *domain_name;
    /* identifies the NIC's root complex: the smallest domain_name among the NICs under that
     * root complex. Every process on the node computes the same value, which the root complex
     * object itself (opal_common_ofi_pci_root_id()) does not provide: its key is an address that
     * is only meaningful within one process. A NIC whose root complex is unknown is its own group. */
    const char *root_complex;
    /* hwloc logical index of the root complex's host bridge, the same on every process and in
     * PCI bus order; UINT_MAX when unknown */
    unsigned order;
} mca_btl_ofi_nic_t;

/* qsort() comparator for an array of mca_btl_ofi_nic_t: by root complex, in PCI bus order, then by
 * domain name. NICs under one root complex end up contiguous, and every process on the node gets
 * the same order. */
static int mca_btl_ofi_nic_compare(const void *a, const void *b)
{
    const mca_btl_ofi_nic_t *x = (const mca_btl_ofi_nic_t *) a;
    const mca_btl_ofi_nic_t *y = (const mca_btl_ofi_nic_t *) b;
    int rc;

    if (x->order != y->order) {
        return (x->order < y->order) ? -1 : 1;
    }
    rc = strcmp(x->root_complex, y->root_complex);
    return (0 != rc) ? rc : strcmp(x->domain_name, y->domain_name);
}

/* Where this process's accelerator sits among the node's accelerators of the same kind. */
typedef struct {
    /* key of its root complex, as returned by opal_common_ofi_pci_root_id() */
    uintptr_t root;
    /* its position among those under its root complex, and how many there are */
    int index_in_root;
    int num_in_root;
    /* its position among those on the node, and how many there are */
    int index_in_node;
    int num_in_node;
} mca_btl_ofi_accelerator_t;

/* Find the accelerator this process uses. Returns OPAL_ERR_NOT_AVAILABLE when there is none, or
 * when it is not known yet. */
static int mca_btl_ofi_my_accelerator(mca_btl_ofi_accelerator_t *accel)
{
    opal_accelerator_pci_attr_t pci = {0};
    hwloc_obj_t mine, obj = NULL;
    int num_devices = 0, dev_id = 0;

    if (NULL == opal_accelerator.num_devices || NULL == opal_accelerator.get_device
        || NULL == opal_accelerator.get_device_pci_attr) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    if (OPAL_SUCCESS != opal_accelerator.num_devices(&num_devices) || 1 > num_devices) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    if (1 < num_devices) {
        /* The process sees several devices, so it has to have selected one. Device 0 is also what
         * a runtime reports when nothing was selected, and taking it at its word would send every
         * process on the node to the NICs near device 0. */
        if (OPAL_SUCCESS != opal_accelerator.get_device(&dev_id) || 1 > dev_id) {
            return OPAL_ERR_NOT_AVAILABLE;
        }
    }
    if (OPAL_SUCCESS != opal_accelerator.get_device_pci_attr(dev_id, &pci)) {
        return OPAL_ERR_NOT_AVAILABLE;
    }

    if (0 > opal_hwloc_base_get_topology() || NULL == opal_hwloc_topology) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    mine = hwloc_get_pcidev_by_busid(opal_hwloc_topology, pci.domain_id, pci.bus_id, pci.device_id,
                                     pci.function_id);
    if (NULL == mine) {
        return OPAL_ERR_NOT_AVAILABLE;
    }

    memset(accel, 0, sizeof(*accel));
    accel->root = opal_common_ofi_pci_obj_root_id(mine);
    while (NULL != (obj = hwloc_get_next_pcidev(opal_hwloc_topology, obj))) {
        if (obj->attr->pcidev.vendor_id != mine->attr->pcidev.vendor_id
            || obj->attr->pcidev.class_id != mine->attr->pcidev.class_id) {
            continue;
        }
        if (obj == mine) {
            accel->index_in_root = accel->num_in_root;
            accel->index_in_node = accel->num_in_node;
        }
        if (opal_common_ofi_pci_obj_root_id(obj) == accel->root) {
            accel->num_in_root++;
        }
        accel->num_in_node++;
    }

    return OPAL_SUCCESS;
}

/* The first of num_ranks local ranks in block number block, when they are divided into num_blocks
 * contiguous blocks. */
static inline int mca_btl_ofi_block_first(int block, int num_blocks, int num_ranks)
{
    return (int) (((long) block * num_ranks + num_blocks - 1) / num_blocks);
}

#if PMIX_NUMERIC_VERSION >= 0x00060000
/* Whether a libfabric domain is the NIC whose OS name is osname: the same name, or that name
 * followed by the suffix a provider adds for an endpoint type, as EFA names the RDM domain of
 * rdmap85s0 "rdmap85s0-rdm". */
static bool mca_btl_ofi_domain_is_nic(const char *domain, const char *osname)
{
    size_t len = strlen(osname);

    return 0 == strncmp(domain, osname, len) && ('\0' == domain[len] || '-' == domain[len]);
}
#endif

/* A launcher that maps processes by device, such as PRRTE with --map-by device=gpu:nic=N,
 * reports each process's devices in PMIX_DEVICE_ID, and usually also restricts what the provider
 * shows the process to those NICs. Move the domains that are NICs assigned to this process to the
 * front of domains[], keeping their order, and return how many there are: 0 when the launcher
 * assigned none. */
static int mca_btl_ofi_assigned_nics(const char **domains, int num_domains)
{
    int nfound = 0;
#if PMIX_NUMERIC_VERSION >= 0x00060000
    pmix_info_t directive;
    pmix_value_t *val = NULL;
    pmix_device_t *devs;
    size_t ndevs;
    pmix_status_t rc;

    if (opal_process_info.is_singleton || 0 == num_domains) {
        return 0;
    }

    PMIx_Info_load(&directive, PMIX_OPTIONAL, NULL, PMIX_BOOL);
    rc = PMIx_Get(&opal_process_info.myprocid, PMIX_DEVICE_ID, &directive, 1, &val);
    PMIx_Info_destruct(&directive);
    if (PMIX_SUCCESS != rc || NULL == val) {
        return 0;
    }
    if (PMIX_DATA_ARRAY != val->type || NULL == val->data.darray
        || PMIX_DEVICE != val->data.darray->type) {
        PMIX_VALUE_RELEASE(val);
        return 0;
    }

    devs = (pmix_device_t *) val->data.darray->array;
    ndevs = val->data.darray->size;
    for (int i = 0; i < num_domains; i++) {
        for (size_t k = 0; k < ndevs; k++) {
            if (0 == (devs[k].type & (PMIX_DEVTYPE_NETWORK | PMIX_DEVTYPE_OPENFABRICS))
                || NULL == devs[k].osname) {
                continue;
            }
            if (mca_btl_ofi_domain_is_nic(domains[i], devs[k].osname)) {
                const char *tmp = domains[nfound];

                domains[nfound++] = domains[i];
                domains[i] = tmp;
                break;
            }
        }
    }
    PMIX_VALUE_RELEASE(val);
#else
    (void) domains;
    (void) num_domains;
#endif
    return nfound;
}

/* validate information returned from fi_getinfo().
 * return OPAL_ERROR if we dont have what we need. */
static int validate_info(struct fi_info *info, uint64_t required_caps, char **include_list,
                         char **exclude_list)
{
    int mr_mode;

    if (NULL != include_list
        && !opal_common_ofi_is_in_list(include_list, info->fabric_attr->prov_name)) {
        opal_output_verbose(1, opal_common_ofi.output,
                            "%s:%d: btl:ofi: \"%s\" not in include list\n", __FILE__, __LINE__,
                            info->fabric_attr->prov_name);
        return OPAL_ERROR;
    } else if (NULL != exclude_list
               && opal_common_ofi_is_in_list(exclude_list, info->fabric_attr->prov_name)) {
        opal_output_verbose(1, opal_common_ofi.output, "%s:%d: btl:ofi: \"%s\" in exclude list\n",
                            __FILE__, __LINE__, info->fabric_attr->prov_name);
        return OPAL_ERROR;
    }

    BTL_VERBOSE(("validating device: %s", info->domain_attr->name));

    /* EFA does not fulfill FI_DELIVERY_COMPLETE requirements in prior libfabric
     * versions. The prov version is set as:
     * FI_VERSION(FI_MAJOR_VERSION * 100 + FI_MINOR_VERSION, FI_REVISION_VERSION * 10)
     * Thus, FI_VERSION(112,0) corresponds to libfabric 1.12.0
     */
    if (!strncasecmp(info->fabric_attr->prov_name, "efa", 3)
        && FI_VERSION_LT(info->fabric_attr->prov_version, FI_VERSION(112, 0))) {
        BTL_VERBOSE(("unsupported libfabric efa version"));
        return OPAL_ERROR;
    }

    /* ofi_rxm does not fulfill FI_DELIVERY_COMPLETE requirements. Thus we
     * exclude it if it's detected.
     */
    if (strstr(info->fabric_attr->prov_name, "ofi_rxm")) {
        BTL_VERBOSE(("ofi_rxm does not support FI_DELIVERY_COMPLETE"));
        return OPAL_ERROR;
    }

    /* we need exactly all the required bits */
    if ((info->caps & required_caps) != required_caps) {
        BTL_VERBOSE(("unsupported caps"));
        return OPAL_ERROR;
    }

    /* we need FI_EP_RDM */
    if (info->ep_attr->type != FI_EP_RDM) {
        BTL_VERBOSE(("unsupported EP type"));
        return OPAL_ERROR;
    }

    mr_mode = info->domain_attr->mr_mode;

    if (!(mr_mode == MCA_BTL_OFI_MR_BASIC || mr_mode == MCA_BTL_OFI_MR_SCALABLE
#if defined(FI_MR_HMEM)
          || (mr_mode & ~(FI_MR_VIRT_ADDR | FI_MR_ALLOCATED | FI_MR_PROV_KEY | FI_MR_ENDPOINT | FI_MR_HMEM)) == 0)) {
#else
          || (mr_mode & ~(FI_MR_VIRT_ADDR | FI_MR_ALLOCATED | FI_MR_PROV_KEY | FI_MR_ENDPOINT)) == 0)) {
#endif
        BTL_VERBOSE(("unsupported MR mode"));
        return OPAL_ERROR;
    }

    if (!(info->tx_attr->op_flags | FI_DELIVERY_COMPLETE)) {
        BTL_VERBOSE(("the endpoint tx_ctx does not support FI_DELIVERY_COMPLETE"));
        return OPAL_ERROR;
    }

    BTL_VERBOSE(("device: %s is good to go.", info->domain_attr->name));
    return OPAL_SUCCESS;
}

/* Register the MCA parameters */
static int mca_btl_ofi_component_register(void)
{
    int ret;
    char *msg;
    mca_btl_ofi_module_t *module = &mca_btl_ofi_module_template;

    opal_asprintf(
        &msg,
        "BTL OFI mode of operation. Valid values are: %d = One-Sided only, %d=Two-Sided only, "
        "%d = Both one and two sided. BTL OFI is only optimized for one-sided communication",
        MCA_BTL_OFI_MODE_ONE_SIDED, MCA_BTL_OFI_MODE_TWO_SIDED, MCA_BTL_OFI_MODE_FULL_SUPPORT);
    if (NULL == msg) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    mca_btl_ofi_component.mode = MCA_BTL_OFI_MODE_FULL_SUPPORT;
    (void) mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version, "mode", msg,
                                           MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_5,
                                           MCA_BASE_VAR_SCOPE_READONLY,
                                           &mca_btl_ofi_component.mode);

    mca_btl_ofi_component.requested_modules_per_proc = 0;
    (void) mca_base_component_var_register(
        &mca_btl_ofi_component.super.btl_version, "modules_per_proc",
        "Number of modules (NICs) each process opens. 0 (default) divides the visible NICs "
        "among the local processes. Experimental.",
        MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_5, MCA_BASE_VAR_SCOPE_READONLY,
        &mca_btl_ofi_component.requested_modules_per_proc);

    mca_btl_ofi_component.accelerator_nics = true;
    (void) mca_base_component_var_register(
        &mca_btl_ofi_component.super.btl_version, "accelerator_nics",
        "Whether each process opens the NICs under the same PCI root complex as the accelerator it "
        "uses. When false, or when the accelerator is not known, NICs are divided among the local "
        "processes by local rank, which can use more of the node's NICs when few processes send "
        "mostly host memory.",
        MCA_BASE_VAR_TYPE_BOOL, NULL, 0, 0, OPAL_INFO_LVL_5, MCA_BASE_VAR_SCOPE_READONLY,
        &mca_btl_ofi_component.accelerator_nics);

    mca_btl_ofi_component.num_cqe_read = MCA_BTL_OFI_NUM_CQE_READ;

    (void) mca_base_component_var_register(
        &mca_btl_ofi_component.super.btl_version, "num_cq_read",
        "Number of completion entries to read from a single cq_read. ", MCA_BASE_VAR_TYPE_INT, NULL,
        0, 0, OPAL_INFO_LVL_5, MCA_BASE_VAR_SCOPE_READONLY, &mca_btl_ofi_component.num_cqe_read);

    ofi_progress_mode = "unspec";
    (void)
        mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version, "progress_mode",
                                        "requested provider progress mode. [unspec, auto, manual]"
                                        "(default: unspec)",
                                        MCA_BASE_VAR_TYPE_STRING, NULL, 0, 0, OPAL_INFO_LVL_5,
                                        MCA_BASE_VAR_SCOPE_READONLY, &ofi_progress_mode);

    mca_btl_ofi_component.num_contexts_per_module = 1;
    (void) mca_base_component_var_register(
        &mca_btl_ofi_component.super.btl_version, "num_contexts_per_module",
        "number of communication context per module to create. "
        "This should increase multithreaded performance but it is "
        "advised that this number should be lower than total cores.",
        MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_5, MCA_BASE_VAR_SCOPE_READONLY,
        &mca_btl_ofi_component.num_contexts_per_module);

    disable_sep = false;
    (void) mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version, "disable_sep",
                                           "force btl/ofi to never use scalable endpoint.",
                                           MCA_BASE_VAR_TYPE_BOOL, NULL, 0, 0, OPAL_INFO_LVL_5,
                                           MCA_BASE_VAR_SCOPE_READONLY, &disable_sep);

    mca_btl_ofi_component.progress_threshold = MCA_BTL_OFI_DEFAULT_PROGRESS_THRESHOLD;
    (void)
        mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version,
                                        "progress_threshold",
                                        "number of outstanding operation before btl will progress "
                                        "automatically. Tuning this might improve performance on "
                                        "certain type of application.",
                                        MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_5,
                                        MCA_BASE_VAR_SCOPE_READONLY,
                                        &mca_btl_ofi_component.progress_threshold);

    /* A message the provider takes in one send costs one network latency, while ob1's
     * rendezvous adds a round trip and an RDMA read. Providers such as efa carry
     * messages much larger than 4 KB in one send with their own protocol, so let
     * fragments reach 64 KB, clamped to what the provider accepts. */
    mca_btl_ofi_component.frag_size = 65536;
    (void) mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version, "frag_size",
                                           "Payload bytes of one fragment, which is also the eager "
                                           "limit and the largest send; clamped to the provider's "
                                           "maximum message size (default: 65536)",
                                           MCA_BASE_VAR_TYPE_SIZE_T, NULL, 0, 0, OPAL_INFO_LVL_5,
                                           MCA_BASE_VAR_SCOPE_READONLY,
                                           &mca_btl_ofi_component.frag_size);

    mca_btl_ofi_component.rd_num = MCA_BTL_OFI_DEFAULT_RD_NUM;
    (void) mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version, "rd_num",
                                           "Number of receive descriptor posted per context.",
                                           MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_5,
                                           MCA_BASE_VAR_SCOPE_READONLY,
                                           &mca_btl_ofi_component.rd_num);

    mca_btl_ofi_component.disable_inject = false;
    (void) mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version, "disable_inject",
                                           "disable use of fi_inject for short messages.",
                                           MCA_BASE_VAR_TYPE_BOOL, NULL, 0, 0, OPAL_INFO_LVL_5,
                                           MCA_BASE_VAR_SCOPE_READONLY,
                                           &mca_btl_ofi_component.disable_inject);

    mca_btl_ofi_component.disable_hmem = false;
    mca_base_component_var_register(&mca_btl_ofi_component.super.btl_version,
                                    "disable_hmem",
                                    "Disable HMEM usage",
                                    MCA_BASE_VAR_TYPE_BOOL, NULL, 0, 0,
                                    OPAL_INFO_LVL_5,
                                    MCA_BASE_VAR_SCOPE_READONLY,
                                    &mca_btl_ofi_component.disable_hmem);


    /* for now we want this component to lose to the MTL. */
    module->super.btl_exclusivity = MCA_BTL_EXCLUSIVITY_HIGH - 50;

    ret = opal_common_ofi_mca_register(&mca_btl_ofi_component.super.btl_version);
    if (OPAL_SUCCESS != ret) {
        return ret;
    }

    return mca_btl_base_param_register(&mca_btl_ofi_component.super.btl_version, &module->super);
}

static int mca_btl_ofi_component_open(void)
{
    mca_btl_ofi_component.module_count = 0;
    return opal_common_ofi_open();
}

/*
 * component cleanup - sanity checking of queue lengths
 */
static int mca_btl_ofi_component_close(void)
{
    int ret;
    ret = opal_common_ofi_close();
    free(mca_btl_ofi_component.modules);
    mca_btl_ofi_component.modules = NULL;
    /* If we don't sleep, sockets provider freaks out. Ummm this is a scary comment */
    sleep(1);
    return ret;
}

void mca_btl_ofi_exit(void)
{
    BTL_ERROR(("BTL OFI will now abort."));
    exit(1);
}

/*
 *  OFI component initialization:
 *   read interface list from kernel and compare against component parameters
 *   then create a BTL instance for selected interfaces
 */

static mca_btl_base_module_t **mca_btl_ofi_component_init(int *num_btl_modules,
                                                          bool enable_progress_threads,
                                                          bool enable_mpi_threads)
{
    /* for this BTL to be useful the interface needs to support RDMA and certain atomic operations
     */
    int rc;
    uint64_t progress_mode;
    unsigned resource_count = 0;
    struct mca_btl_base_module_t **base_modules = NULL;
    char **include_list = NULL, **exclude_list = NULL;

    BTL_VERBOSE(("initializing ofi btl"));

    /* Set up libfabric hints. */
    uint32_t libfabric_api;
    libfabric_api = fi_version();

    /* bail if OFI version is less than 1.5. */
    if (libfabric_api < FI_VERSION(1, 9)) {
        BTL_VERBOSE(("ofi btl disqualified because OFI version < 1.9."));
        return NULL;
    }

    struct fi_info *info, *info_list = NULL;
    const char **unique_domains = NULL;
    struct fi_info hints = {0};
    struct fi_ep_attr ep_attr = {0};
    struct fi_rx_attr rx_attr = {0};
    struct fi_tx_attr tx_attr = {0};
    struct fi_fabric_attr fabric_attr = {0};
    struct fi_domain_attr domain_attr = {0};
    uint64_t required_caps;

    switch (mca_btl_ofi_component.mode) {

    case MCA_BTL_OFI_MODE_TWO_SIDED:
        mca_btl_ofi_component.two_sided_enabled = true;
        required_caps = MCA_BTL_OFI_TWO_SIDED_REQUIRED_CAPS;
        break;

    case MCA_BTL_OFI_MODE_FULL_SUPPORT:
        mca_btl_ofi_component.two_sided_enabled = true;
        required_caps = MCA_BTL_OFI_ONE_SIDED_REQUIRED_CAPS | MCA_BTL_OFI_TWO_SIDED_REQUIRED_CAPS;
        break;

    default:
        /* default to only one sided. */
        required_caps = MCA_BTL_OFI_ONE_SIDED_REQUIRED_CAPS;
        break;
    }

    fabric_attr.prov_name = NULL;

    opal_output_verbose(1, opal_common_ofi.output, "%s:%d: btl:ofi:provider_include = \"%s\"\n",
                        __FILE__, __LINE__, *opal_common_ofi.prov_include);
    opal_output_verbose(1, opal_common_ofi.output, "%s:%d: btl:ofi:provider_exclude = \"%s\"\n",
                        __FILE__, __LINE__, *opal_common_ofi.prov_exclude);

    if (NULL != *opal_common_ofi.prov_include) {
        include_list = opal_argv_split(*opal_common_ofi.prov_include, ',');
    } else if (NULL != *opal_common_ofi.prov_exclude) {
        exclude_list = opal_argv_split(*opal_common_ofi.prov_exclude, ',');
    }

    domain_attr.mr_mode = MCA_BTL_OFI_REQUESTED_MR_MODE;

    /* message progression mode. */
    if (!strcmp(ofi_progress_mode, "auto")) {
        progress_mode = FI_PROGRESS_AUTO;
    } else if (!strcmp(ofi_progress_mode, "manual")) {
        progress_mode = FI_PROGRESS_MANUAL;
    } else {
        progress_mode = FI_PROGRESS_UNSPEC;
    }

    domain_attr.control_progress = progress_mode;
    domain_attr.data_progress = progress_mode;

    if (enable_mpi_threads || enable_progress_threads) {
        domain_attr.threading = FI_THREAD_SAFE;
    } else {
        domain_attr.threading = FI_THREAD_DOMAIN;
    }

#if OPAL_OFI_HAVE_FI_PROGRESS_CONTROL_UNIFIED
    if (domain_attr.threading == FI_THREAD_DOMAIN && progress_mode == FI_PROGRESS_UNSPEC) {
#if FI_MAJOR_VERSION >= 2
        domain_attr.progress = FI_PROGRESS_CONTROL_UNIFIED;
#elif FI_MAJOR_VERSION == 1 && FI_MINOR_VERSION >= 21
        domain_attr.control_progress = FI_PROGRESS_CONTROL_UNIFIED;
#endif
    }
#endif

    /* select endpoint type */
    ep_attr.type = FI_EP_RDM;

    /* ask for capabilities */
    /* TODO: catch the caps here. */
    hints.caps = required_caps;

    /* Ask for completion context */
    hints.mode = FI_CONTEXT | FI_CONTEXT2;

    hints.fabric_attr = &fabric_attr;
    hints.domain_attr = &domain_attr;
    hints.ep_attr = &ep_attr;
    hints.tx_attr = &tx_attr;
    hints.rx_attr = &rx_attr;

    /* for now */
    tx_attr.iov_limit = 1;
    rx_attr.iov_limit = 1;

    tx_attr.op_flags = FI_DELIVERY_COMPLETE | FI_COMPLETION;
    rx_attr.op_flags = FI_COMPLETION;

    mca_btl_ofi_component.module_count = 0;

#if defined(FI_HMEM)
    /* Request device transfer capabilities, separate from required_caps */
    if (false == mca_btl_ofi_component.disable_hmem) {
        hints.caps |= FI_HMEM;
        hints.domain_attr->mr_mode |= FI_MR_HMEM;
    }
no_hmem:
#endif

    /* Share what the MTL already opened. On a node with GPUs, where this btl carries
     * point-to-point traffic over several NICs, share only the fabric: with the domain in
     * the hints libfabric returns that one NIC, and the btl would be left with it alone.
     * mca_btl_ofi_init_device() still reuses the shared domain for its own NIC. */
    hints.fabric_attr->fabric = opal_common_ofi.fabric;
    hints.domain_attr->domain = mca_btl_ofi_node_has_gpus() ? NULL : opal_common_ofi.domain;

    /* Do the query. The earliest version that supports FI_HMEM hints is 1.9.
     * The earliest version the explictly allow provider to call CUDA API is 1.18  */
    rc = fi_getinfo(FI_VERSION(1, 18), NULL, NULL, 0, &hints, &info_list);
    if (FI_ENODATA == -rc && (hints.fabric_attr->fabric || hints.domain_attr->domain)) {
        /* Retry without fabric and domain */
        hints.fabric_attr->fabric = NULL;
        hints.domain_attr->domain = NULL;
        rc = fi_getinfo(FI_VERSION(1, 18), NULL, NULL, 0, &hints, &info_list);
    }
    if (FI_ENOSYS == -rc) {
        rc = fi_getinfo(FI_VERSION(1, 9), NULL, NULL, 0, &hints, &info_list);
    }

    if ((FI_ENODATA == -rc)
        || (0 == rc && include_list
            && 0 == opal_common_ofi_count_providers_in_list(info_list, include_list))
        || (0 == rc && !include_list && exclude_list
            && opal_common_ofi_providers_subset_of_list(info_list, exclude_list))) {
#if defined(FI_HMEM)
        /* Attempt selecting a provider without FI_HMEM hints */
        if (hints.caps & FI_HMEM) {
            hints.caps &= ~FI_HMEM;
            hints.domain_attr->mr_mode &= ~FI_MR_HMEM;
            if (info_list) {
                (void) fi_freeinfo(info_list);
                info_list = NULL;
            }
            goto no_hmem;
        }
#endif
        /* It is not an error if no information is returned. */
        goto out;
    } else if (0 != rc) {
        BTL_VERBOSE(("fi_getinfo failed with code %d: %s", rc, fi_strerror(-rc)));
        goto out;
    }

#if defined(FI_HMEM)
    /* If we get to this point with FI_HMEM hint set, we want it to be a
     * required capability
     */
    if (hints.caps & FI_HMEM) {
        /* The EFA provider has a bug where it incorrectly advertises FI_HMEM +
         * FI_ATOMIC capability without being able to provide that support in
         * versions before libfabric 1.18.0
         */
        if (libfabric_api < FI_VERSION(1, 18) && !strncasecmp(info_list->fabric_attr->prov_name, "efa", 3)) {
            hints.caps &= ~FI_HMEM;
            hints.domain_attr->mr_mode &= ~FI_MR_HMEM;
            goto no_hmem;
        }
        required_caps |= FI_HMEM;
    }
#endif

    /* count the number of resources/ */
    info = info_list;
    while (info) {
        resource_count++;
        info = info->next;
    }
    BTL_VERBOSE(("ofi btl found %d possible resources.", resource_count));

    info = info_list;

    /* Count unique NIC domains for the selected provider to determine how many
     * modules this process should create. This avoids creating resources that
     * will never be used. We match by both provider name and domain name to
     * avoid double-counting entries that share a physical NIC but differ in
     * provider variant (e.g., efa vs efa-direct) or attributes. */
    int num_nics = 0;
    const char *first_prov = NULL;
    if (resource_count > 0) {
        unique_domains = (const char **) calloc(resource_count, sizeof(const char *));
    }
    {
        struct fi_info *tmp = info_list;
        while (tmp && NULL != unique_domains) {
            if (OPAL_SUCCESS == validate_info(tmp, required_caps, include_list, exclude_list)) {
                /* validate_info() succeeded, so it already dereferenced both
                 * fabric_attr and domain_attr; they are guaranteed non-NULL. */
                const char *p = tmp->fabric_attr->prov_name;
                const char *d = tmp->domain_attr->name;
                if (NULL == first_prov) first_prov = p;
                if (NULL != first_prov && NULL != p && 0 == strcmp(first_prov, p) && NULL != d) {
                    /* Only count unique domain names */
                    bool dup = false;
                    for (int i = 0; i < num_nics; i++) {
                        if (0 == strcmp(unique_domains[i], d)) { dup = true; break; }
                    }
                    if (!dup) {
                        unique_domains[num_nics] = d;
                        num_nics++;
                    }
                }
            }
            tmp = tmp->next;
        }
    }
    /* Sort the unique domain names so the list order is deterministic and
     * identical on every process regardless of how the provider ordered
     * its fi_getinfo() results. */
    if (1 < num_nics) {
        qsort(unique_domains, num_nics, sizeof(unique_domains[0]),
              domain_name_compare);
    }

    /* When the launcher assigned this process its NICs, use all of them and none of the others:
     * the split below assumes this process sees every NIC on the node, and given only its own
     * share it would open a fraction of that. */
    int num_assigned = mca_btl_ofi_assigned_nics(unique_domains, num_nics);
    if (0 < num_assigned) {
        BTL_VERBOSE(("ofi btl: using the %d of %d NIC(s) that the launcher assigned", num_assigned,
                     num_nics));
        num_nics = num_assigned;
    }

    /* Distribute NICs evenly across local processes */
    int num_local_procs = (int)(opal_process_info.num_local_peers + 1);
    int modules_per_proc = (0 < num_assigned) ? num_nics
                           : ((num_nics > num_local_procs) ? (num_nics / num_local_procs) : 1);
    int my_local_rank = (int) opal_process_info.my_local_rank;

    /* Work out which PCI root complex each NIC sits under, and reorder the
     * list so that each root complex is one contiguous run.
     *
     * This matters because driving concurrent traffic through NICs under more
     * than one root complex can be far slower than using fewer NICs under a
     * single one, so a process is better off confined to one of them. Without
     * this, whether a process straddles root complexes is decided by wherever
     * its NICs happen to land in the sorted list -- which is to say, by
     * accident.
     *
     * If the PCI topology cannot be determined, group_start stays empty and
     * the plain even split below is used unchanged. */
    int *group_start = NULL;
    int *group_size = NULL;
    int num_groups = 0;
    /* This process's accelerator, and the group of NICs under the same root complex as it: -1
     * when the accelerator is not known or has no NIC there. */
    mca_btl_ofi_accelerator_t accel;
    int accel_group = -1;

    /* An assigned set was already chosen by locality, so it is used as it is. */
    if (1 < num_nics && 0 == num_assigned) {
        mca_btl_ofi_nic_t *nics = (mca_btl_ofi_nic_t *) calloc(num_nics, sizeof(*nics));
        uintptr_t *roots = (uintptr_t *) calloc(num_nics, sizeof(*roots));

        if (NULL != nics && NULL != roots) {
            int resolved = 0;

            for (int i = 0; i < num_nics; i++) {
                nics[i].domain_name = unique_domains[i];
                nics[i].root_complex = unique_domains[i];
                nics[i].order = UINT_MAX;
                for (info = info_list; NULL != info; info = info->next) {
                    if (OPAL_SUCCESS
                        != validate_info(info, required_caps, include_list, exclude_list)) {
                        continue;
                    }
                    if (0 == strcmp(unique_domains[i], info->domain_attr->name)) {
                        if (OPAL_SUCCESS == opal_common_ofi_pci_root_id(info, &roots[i])) {
                            nics[i].order = ((hwloc_obj_t) roots[i])->logical_index;
                            resolved++;
                        }
                        break;
                    }
                }
            }

            /* Name each group by the smallest domain name in it. Every process
             * on the node reaches the same answer, which keeps the ordering
             * agreed even though the root complex keys themselves do not
             * travel between processes. */
            for (int i = 0; i < num_nics; i++) {
                if (0 == roots[i]) {
                    continue;
                }
                for (int j = 0; j < num_nics; j++) {
                    if (roots[j] == roots[i] && strcmp(nics[j].domain_name, nics[i].root_complex) < 0) {
                        nics[i].root_complex = nics[j].domain_name;
                    }
                }
            }

            if (0 < resolved) {
                const char *accel_root_complex = NULL;

                if (mca_btl_ofi_component.accelerator_nics
                    && OPAL_SUCCESS == mca_btl_ofi_my_accelerator(&accel)) {
                    for (int i = 0; i < num_nics; i++) {
                        if (roots[i] == accel.root) {
                            accel_root_complex = nics[i].root_complex;
                            break;
                        }
                    }
                }

                qsort(nics, num_nics, sizeof(*nics), mca_btl_ofi_nic_compare);

                group_start = (int *) calloc(num_nics, sizeof(int));
                group_size = (int *) calloc(num_nics, sizeof(int));
                if (NULL != group_start && NULL != group_size) {
                    for (int i = 0; i < num_nics; i++) {
                        unique_domains[i] = nics[i].domain_name;
                        if (0 == i || 0 != strcmp(nics[i].root_complex, nics[i - 1].root_complex)) {
                            group_start[num_groups] = i;
                            if (NULL != accel_root_complex
                                && 0 == strcmp(nics[i].root_complex, accel_root_complex)) {
                                accel_group = num_groups;
                            }
                            num_groups++;
                        }
                        group_size[num_groups - 1]++;
                    }
                    BTL_VERBOSE(("ofi btl: %d NIC(s) across %d PCI root complex(es)", num_nics,
                                 num_groups));
                } else {
                    free(group_start);
                    free(group_size);
                    group_start = NULL;
                    group_size = NULL;
                    num_groups = 0;
                }
            }
        }
        free(nics);
        free(roots);
    }

    /* Each local process takes a disjoint, contiguous slice of the sorted
     * unique NIC (domain) list so that local processes do not collapse
     * onto the same NICs. The list order is identical on all processes on
     * a node, so slices are disjoint whenever there are at least as many
     * NICs as local processes. */
    if (0 < mca_btl_ofi_component.requested_modules_per_proc) {
        modules_per_proc = (mca_btl_ofi_component.requested_modules_per_proc < num_nics)
                               ? mca_btl_ofi_component.requested_modules_per_proc : num_nics;
        if (1 > modules_per_proc) {
            modules_per_proc = 1;
        }
    }
    int slice_start = 0;
    int slice_wrap_start = 0;
    int slice_wrap_len = num_nics;

    if (0 < num_groups) {
        /* Hand each process one root complex, sharing a complex between
         * processes when there are more processes than complexes, and split
         * that complex's NICs among the processes that share it. */
        int g, peers_here, rank_here;

        if (0 <= accel_group) {
            /* Take the root complex of this process's accelerator. Which accelerators the other
             * processes use is not known here, so expect them to be spread evenly, and take the
             * share of the NICs that goes with this accelerator's position under the complex. */
            int sharing, share;

            g = accel_group;
            peers_here = (num_local_procs + num_groups - 1) / num_groups;
            /* When processes outnumber accelerators, tell those on one accelerator apart by local
             * rank, whether ranks were given to accelerators in blocks or round-robin. */
            sharing = (peers_here + accel.num_in_root - 1) / accel.num_in_root;
            if (((long) my_local_rank * accel.num_in_node) / num_local_procs
                == accel.index_in_node) {
                share = my_local_rank
                        - mca_btl_ofi_block_first(accel.index_in_node, accel.num_in_node,
                                                  num_local_procs);
            } else {
                share = my_local_rank / accel.num_in_node;
            }
            rank_here = accel.index_in_root * sharing + (share % sharing);
        } else {
            /* Contiguous blocks of local ranks share a complex, matching the usual
             * rank -> accelerator placement (accelerator = local_rank * n / local_size),
             * where consecutive ranks sit on the same complex. Round-robin
             * (local_rank % num_groups) hands ranks 0 and 1 different complexes and
             * puts most of them away from their GPU. */
            int first, next;

            g = (int) (((long) my_local_rank * num_groups) / num_local_procs);
            first = mca_btl_ofi_block_first(g, num_groups, num_local_procs);
            next = mca_btl_ofi_block_first(g + 1, num_groups, num_local_procs);
            peers_here = (next > first) ? next - first : 1;
            rank_here = my_local_rank - first;
        }
        BTL_VERBOSE(("ofi btl: using NICs under root complex %d, chosen by %s", g,
                     (0 <= accel_group) ? "this process's accelerator" : "local rank"));
        int per_proc = group_size[g] / peers_here;

        if (1 > per_proc) {
            per_proc = 1;
        }
        modules_per_proc = (0 < mca_btl_ofi_component.requested_modules_per_proc)
                               ? ((mca_btl_ofi_component.requested_modules_per_proc < group_size[g])
                                  ? mca_btl_ofi_component.requested_modules_per_proc : group_size[g])
                               : per_proc;
        slice_wrap_start = group_start[g];
        slice_wrap_len = group_size[g];
        slice_start = slice_wrap_start + ((rank_here * per_proc) % group_size[g]);
    } else if (0 < num_nics && 0 == num_assigned) {
        slice_start = (my_local_rank * modules_per_proc) % num_nics;
    }

    free(group_start);
    free(group_size);

    /* Allocate the modules array dynamically based on actual need */
    mca_btl_ofi_component.modules = (mca_btl_ofi_module_t **)
        calloc(modules_per_proc, sizeof(mca_btl_ofi_module_t *));
    if (NULL == mca_btl_ofi_component.modules) {
        goto out;
    }
    mca_btl_ofi_component.modules_allocated = modules_per_proc;

    /* Create one module per NIC (domain) in this process' slice of the
     * unique-domain list. Pin to a single provider (the first valid one)
     * so all modules share one address format. */
    for (int mi = 0; mi < modules_per_proc && 0 < num_nics; mi++) {
        const char *want
            = unique_domains[slice_wrap_start
                             + ((slice_start - slice_wrap_start + mi) % slice_wrap_len)];
        for (info = info_list; NULL != info; info = info->next) {
            if (OPAL_SUCCESS != validate_info(info, required_caps, include_list, exclude_list)) {
                continue;
            }
            /* validate_info() succeeded, so it already dereferenced both
             * fabric_attr and domain_attr; they are guaranteed non-NULL. */
            const char *prov = info->fabric_attr->prov_name;
            const char *d = info->domain_attr->name;
            if (NULL != first_prov && NULL != prov && NULL != d
                && 0 == strcmp(first_prov, prov) && 0 == strcmp(want, d)) {
                (void) mca_btl_ofi_init_device(info);
                break;
            }
        }
    }

    if (0 == mca_btl_ofi_component.module_count) {
        BTL_VERBOSE(("No provider is selected"));
        goto out;
    }

    /* Publish all module endpoint names in a single modex blob so peers can
     * pair modules by index. Layout: uint32 nmodules, then per module:
     * uint32 namelen, namelen bytes. */
    {
        size_t total = sizeof(uint32_t);
        for (int mi = 0; mi < mca_btl_ofi_component.module_count; mi++) {
            total += sizeof(uint32_t) + mca_btl_ofi_component.modules[mi]->ep_namelen;
        }
        uint8_t *blob = (uint8_t *) malloc(total);
        if (NULL == blob) {
            BTL_ERROR(("failed to allocate modex blob"));
            goto out;
        }
        uint8_t *p = blob;
        uint32_t nm = (uint32_t) mca_btl_ofi_component.module_count;
        memcpy(p, &nm, sizeof(uint32_t));
        p += sizeof(uint32_t);
        for (int mi = 0; mi < mca_btl_ofi_component.module_count; mi++) {
            uint32_t nl = (uint32_t) mca_btl_ofi_component.modules[mi]->ep_namelen;
            memcpy(p, &nl, sizeof(uint32_t));
            p += sizeof(uint32_t);
            memcpy(p, mca_btl_ofi_component.modules[mi]->ep_name, nl);
            p += nl;
        }
        OPAL_MODEX_SEND(rc, PMIX_GLOBAL, &mca_btl_ofi_component.super.btl_version, blob, total);
        free(blob);
        if (OPAL_SUCCESS != rc) {
            BTL_ERROR(("modex send failed"));
            goto out;
        }
        /* ep_name copies no longer needed after packing into blob */
        for (int mi = 0; mi < mca_btl_ofi_component.module_count; mi++) {
            free(mca_btl_ofi_component.modules[mi]->ep_name);
            mca_btl_ofi_component.modules[mi]->ep_name = NULL;
        }
    }

    /* pass module array back to caller */
    base_modules = calloc(mca_btl_ofi_component.module_count, sizeof(*base_modules));
    if (NULL == base_modules) {
        goto out;
    }

    memcpy(base_modules, mca_btl_ofi_component.modules,
           mca_btl_ofi_component.module_count * sizeof(mca_btl_ofi_component.modules[0]));

    BTL_VERBOSE(("ofi btl initialization complete. found %d suitable transports",
                 mca_btl_ofi_component.module_count));

    *num_btl_modules = mca_btl_ofi_component.module_count;

out:
    if (NULL == base_modules) {
        /* Initialization failed after some modules may already have been
         * created: finalize them so we do not leak libfabric resources. */
        for (int mi = 0; mi < mca_btl_ofi_component.module_count; mi++) {
            if (NULL != mca_btl_ofi_component.modules[mi]) {
                (void) mca_btl_ofi_finalize(
                    (mca_btl_base_module_t *) mca_btl_ofi_component.modules[mi]);
            }
        }
        mca_btl_ofi_component.module_count = 0;
        free(mca_btl_ofi_component.modules);
        mca_btl_ofi_component.modules = NULL;
        mca_btl_ofi_component.modules_allocated = 0;
    }
    free(unique_domains);
    if (include_list) {
        opal_argv_free(include_list);
    }
    if (exclude_list) {
        opal_argv_free(exclude_list);
    }
    if (info_list) {
        (void) fi_freeinfo(info_list);
    }

    return base_modules;
}

static int mca_btl_ofi_init_device(struct fi_info *info)
{
    int rc;
    int *module_count = &mca_btl_ofi_component.module_count;
    size_t namelen;
    size_t num_contexts_to_create;

    char *domain_name = NULL;
    void *ep_name = NULL;

    struct fi_info *ofi_info;
    struct fi_ep_attr *ep_attr;
    struct fi_domain_attr *domain_attr;
    struct fi_av_attr av_attr = {0};
    struct fid_fabric *fabric = NULL;
    struct fid_domain *domain = NULL;
    struct fid_ep *ep = NULL;
    struct fid_av *av = NULL;

    mca_btl_ofi_module_t *module;

    /* Fragments must fit the largest message the provider takes; the module's send limits are
     * derived from the fragment size when it is allocated */
    if (0 < info->ep_attr->max_msg_size
        && mca_btl_ofi_component.frag_size + MCA_BTL_OFI_HDR_SIZE > info->ep_attr->max_msg_size) {
        mca_btl_ofi_component.frag_size = info->ep_attr->max_msg_size - MCA_BTL_OFI_HDR_SIZE;
    }

    module = mca_btl_ofi_module_alloc(mca_btl_ofi_component.mode);
    if (NULL == module) {
        BTL_VERBOSE(("failed allocating ofi module"));
        goto fail;
    }

    /* If the user ask for two sided support, something bad is happening
     * to the MTL, so we will take maximum priority to supersede the MTL. */
    module->super.btl_exclusivity = MCA_BTL_EXCLUSIVITY_DEFAULT;

    /* make a copy of the given info to store on the module */
    ofi_info = fi_dupinfo(info);
    ep_attr = ofi_info->ep_attr;
    domain_attr = ofi_info->domain_attr;

    /* mtl_btl_ofi_rcache_init() initializes patcher which should only
     * take place things are single threaded.  OFI providers may start
     * spawn threads, so initialize the rcache before creating OFI objects
     * to prevent races. */
    mca_btl_ofi_rcache_init(module);

    /* for similar reasons to the rcache call, this must be called
     * during single threaded part of the code and before Libfabric
     * configures its memory monitors.  Easiest to do that before
     * domain open.  Silently ignore not-supported errors, as they
     * are not critical to program correctness, but only indicate
     * that LIbfabric will have to pick a different, possibly less
     * optimal, monitor. */
    rc = opal_common_ofi_export_memory_monitor();
    if (0 != rc && -FI_ENOSYS != rc) {
        BTL_VERBOSE(("Failed to inject Libfabric memory monitor: %s",
                     fi_strerror(-rc)));
    }

    domain_name = strdup(info->domain_attr->name);
    if (NULL == domain_name) {
        BTL_ERROR(("failed to duplicate domain name"));
        goto fail;
    }
    BTL_VERBOSE(
        ("initializing dev:%s provider:%s", domain_name, info->fabric_attr->prov_name));

    /* fabric */
    rc = opal_common_ofi_fi_fabric(ofi_info->fabric_attr, &fabric);
    if (0 != rc) {
        BTL_VERBOSE(("%s failed fi_fabric with err=%s", domain_name, fi_strerror(-rc)));
        goto fail;
    }

    /* domain: reuse the shared one if it belongs to this NIC */
    if (NULL == domain_attr->domain && NULL != opal_common_ofi.domain
        && NULL != opal_common_ofi.domain_name
        && 0 == strcmp(opal_common_ofi.domain_name, domain_name)) {
        domain_attr->domain = opal_common_ofi.domain;
    }
    rc = opal_common_ofi_fi_domain(fabric, ofi_info, &domain);
    if (0 != rc) {
        BTL_VERBOSE(("%s failed fi_domain with err=%s", domain_name, fi_strerror(-rc)));
        goto fail;
    }

    /**
     * Save the maximum sizes.
     */
    mca_btl_ofi_component.max_inject_size = ofi_info->tx_attr->inject_size;
    if (MCA_BTL_OFI_MODE_TWO_SIDED == mca_btl_ofi_component.mode
        || MCA_BTL_OFI_MODE_FULL_SUPPORT == mca_btl_ofi_component.mode) {
        /* A device buffer sent eagerly is copied into a host fragment and out again on the
         * receiver, which costs more than the zero-copy rendezvous once the message is larger
         * than a few KB, so keep the eager limit of device buffers at the old 4 KB fragment size
         * unless the user set one. */
        if (0 == module->super.btl_accelerator_eager_limit) {
            module->super.btl_accelerator_eager_limit = MCA_BTL_OFI_ACCELERATOR_EAGER_LIMIT;
        }
    }

    /* AV */
    av_attr.type = FI_AV_MAP;
    rc = fi_av_open(domain, &av_attr, &av, NULL);
    if (0 != rc) {
        BTL_VERBOSE(("%s failed fi_av_open with err=%s", domain_name, fi_strerror(-rc)));
        goto fail;
    }

    num_contexts_to_create = mca_btl_ofi_component.num_contexts_per_module;

    /* If the domain support scalable endpoint. */
    if (domain_attr->max_ep_tx_ctx > 1 && !disable_sep) {

        BTL_VERBOSE(("btl/ofi using scalable endpoint."));

        if (num_contexts_to_create > domain_attr->max_ep_tx_ctx) {
            BTL_VERBOSE(("cannot create requested %u contexts. (node max=%zu)",
                         module->num_contexts, domain_attr->max_ep_tx_ctx));
            goto fail;
        }

        /* modify the info to let the provider know we are creating x contexts */
        ep_attr->tx_ctx_cnt = num_contexts_to_create;
        ep_attr->rx_ctx_cnt = num_contexts_to_create;

        /* create scalable endpoint */
        rc = fi_scalable_ep(domain, ofi_info, &ep, NULL);
        if (0 != rc) {
            BTL_VERBOSE(
                ("%s failed fi_scalable_ep with err=%s", domain_name, fi_strerror(-rc)));
            goto fail;
        }

        module->num_contexts = num_contexts_to_create;
        module->is_scalable_ep = true;

        /* create contexts */
        module->contexts = mca_btl_ofi_context_alloc_scalable(ofi_info, domain, ep, av,
                                                              module, num_contexts_to_create);

    } else {
        /* warn the user if they want more than 1 context */
        if (num_contexts_to_create > 1) {
            BTL_ERROR(("cannot create %zu contexts as the provider does not support "
                       "scalable endpoint. Falling back to single context endpoint.",
                       num_contexts_to_create));
        }

        BTL_VERBOSE(("btl/ofi using normal endpoint."));

        rc = fi_endpoint(domain, ofi_info, &ep, NULL);
        if (0 != rc) {
            BTL_VERBOSE(("%s failed fi_endpoint with err=%s", domain_name, fi_strerror(-rc)));
            goto fail;
        }

        module->num_contexts = 1;
        module->is_scalable_ep = false;

        /* create contexts */
        module->contexts = mca_btl_ofi_context_alloc_normal(ofi_info, domain, ep, av, module);
    }

    if (NULL == module->contexts) {
        /* error message is already printed */
        goto fail;
    }

    /* enable the endpoint for using */
    rc = fi_enable(ep);
    if (0 != rc) {
        BTL_VERBOSE(("%s failed fi_enable with err=%s", domain_name, fi_strerror(-rc)));
        goto fail;
    }

    /* Everything succeeded, lets create a module for this device. */
    /* store the information. */
    module->fabric_info = ofi_info;
    module->fabric = fabric;
    module->domain = domain;
    module->av = av;
    module->ofi_endpoint = ep;
    module->domain_name = domain_name;
    module->outstanding_rdma = 0;
    module->use_virt_addr = false;
    module->use_fi_mr_bind = false;

#if defined(FI_HMEM)
    if (ofi_info->caps & FI_HMEM) {
        module->super.btl_flags |= MCA_BTL_FLAGS_ACCELERATOR_RDMA;
    }
#endif

    if (ofi_info->domain_attr->mr_mode == MCA_BTL_OFI_MR_BASIC
        || ofi_info->domain_attr->mr_mode & FI_MR_VIRT_ADDR) {
        module->use_virt_addr = true;
    }

    if (ofi_info->domain_attr->mr_mode & FI_MR_ENDPOINT) {
        module->use_fi_mr_bind = true;
    }

    /* create endpoint list */
    OBJ_CONSTRUCT(&module->endpoints, opal_list_t);
    OBJ_CONSTRUCT(&module->module_lock, opal_mutex_t);
    OBJ_CONSTRUCT(&module->id_to_endpoint, opal_hash_table_t);

    rc = opal_hash_table_init(&module->id_to_endpoint, 512);
    if (OPAL_SUCCESS != rc) {
        BTL_ERROR(("error initializing hash table."));
        goto fail;
    }

    rc = opal_common_ofi_fi_getname((fid_t)ep,
                                     &ep_name,
                                     &namelen);
    if (OPAL_SUCCESS != rc) {
        BTL_VERBOSE(("%s failed opal_common_ofi_fi_getname  with err=%d", domain_name, rc));
        goto fail;
    }

    if (TWO_SIDED_ENABLED) {

        /* post wildcard recvs */
        for (int i = 0; i < module->num_contexts; i++) {
            rc = mca_btl_ofi_post_recvs((mca_btl_base_module_t *) module, &module->contexts[i],
                                        mca_btl_ofi_component.rd_num);
            if (OPAL_SUCCESS != rc) {
                goto fail;
            }
        }
    }

    /* Save endpoint name on the module; modex send happens after all modules are created */
    module->ep_name = ep_name;
    module->ep_namelen = namelen;

    /* add this module to the list */
    module->module_index = *module_count;
    mca_btl_ofi_component.modules[(*module_count)++] = module;

    return OPAL_SUCCESS;

fail:
    /* clean up */

    /* close basic ep before closing av */
    if (NULL != ep && !module->is_scalable_ep) {
        fi_close(&ep->fid);
        ep = NULL;
    }

    /* if the contexts have not been initiated, num_contexts should
     * be zero and we skip this. */
    if (NULL != module->contexts) {
        for (int i = 0; i < module->num_contexts; i++) {
            mca_btl_ofi_context_finalize(&module->contexts[i], module->is_scalable_ep);
        }
    }
    free(module->contexts);

    /* check for NULL ep to avoid double-close */
    if (NULL != ep) {
        fi_close(&ep->fid);
    }

    /* close av after closing basic ep */
    if (NULL != av) {
        fi_close(&av->fid);
    }

    if (NULL != domain) {
        opal_common_ofi_domain_release(domain);
    }

    if (NULL != fabric) {
        opal_common_ofi_fabric_release(fabric);
    }
    free(domain_name);
    free(module);

    if (NULL != ep_name) {
        free(ep_name);
    }

    /* not really a failure. just skip this device. */
    return OPAL_ERR_OUT_OF_RESOURCE;
}

/**
 * @brief OFI BTL progress function
 *
 * This function explicitly progresses all workers.
 */
static int mca_btl_ofi_component_progress(void)
{
    int events = 0;
    mca_btl_ofi_context_t *context;

    for (int i = 0; i < mca_btl_ofi_component.module_count; ++i) {
        mca_btl_ofi_module_t *module = mca_btl_ofi_component.modules[i];

        /* progress context we own first. */
        context = get_ofi_context(module);

        if (mca_btl_ofi_context_trylock(context)) {
            events += mca_btl_ofi_context_progress(context);
            mca_btl_ofi_context_unlock(context);
        }

        /* if there is nothing to do, try progress other's. */
        if (events == 0) {
            for (int j = 0; j < module->num_contexts; j++) {

                context = get_ofi_context_rr(module);

                if (mca_btl_ofi_context_trylock(context)) {
                    events += mca_btl_ofi_context_progress(context);
                    mca_btl_ofi_context_unlock(context);
                }

                /* If we did something, good enough. return now.
                 * This is crucial for performance/latency. */
                if (events > 0) {
                    break;
                }
            }
        }
    }

    return events;
}

/** OFI btl component */
mca_btl_ofi_component_t mca_btl_ofi_component = {
    .super =
        {
            .btl_version =
                {
                    MCA_BTL_DEFAULT_VERSION("ofi"),
                    .mca_open_component = mca_btl_ofi_component_open,
                    .mca_close_component = mca_btl_ofi_component_close,
                    .mca_register_component_params = mca_btl_ofi_component_register,
                },
            .btl_data =
                {/* The component is not checkpoint ready */
                 .param_field = MCA_BASE_METADATA_PARAM_NONE},

            .btl_init = mca_btl_ofi_component_init,
            .btl_progress = mca_btl_ofi_component_progress,
        },
};
MCA_BASE_COMPONENT_INIT(opal, btl, ofi)
