/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * The condition keys that are always available in the INI MCA
 * parameter files: what the system, the CPU, the environment and a
 * few sysfs files tell.  They are registered in the key registry (see
 * mca_base_ini_keys.c) with a probe function: the value is computed
 * the first time a section refers to the key.
 *
 * Everything here has to work very early in the startup of a process:
 * before the MCA variable system is fully set up, before hwloc is
 * loaded and before PMIx is initialized.  Hence the keys are limited
 * to what can be obtained from uname(), the CPU identification
 * instructions or registers, a few sysfs/procfs files and the
 * environment.  The keys that need more (the accelerator, hwloc, PMIx)
 * are registered later by the code that knows them.
 */

#include "opal_config.h"

#include <ctype.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef HAVE_UNISTD_H
#    include <unistd.h>
#endif
#ifdef HAVE_SYS_STAT_H
#    include <sys/stat.h>
#endif
#ifdef HAVE_DIRENT_H
#    include <dirent.h>
#endif
#ifdef HAVE_SYS_UTSNAME_H
#    include <sys/utsname.h>
#endif
#ifdef HAVE_CPUID_H
#    include <cpuid.h>
#endif

#include "opal/constants.h"
#include "opal/mca/base/mca_base_ini.h"
#include "opal/util/proc.h"
#include "opal/util/string_copy.h"

/*
 * Cache of what the probes found (several keys are given by one
 * probe).  A key whose value is not
 * available on this system is cached as such (the corresponding
 * *_probed flag is set but the value flag is not).
 */
#define INI_STR_LEN 64

typedef struct {
    bool probed;
    bool available;
    char value[INI_STR_LEN];
} ini_string_cache_t;

typedef struct {
    bool probed;
    bool available;
    long long value;
} ini_number_cache_t;

typedef struct {
    ini_string_cache_t machine;
    ini_string_cache_t os;
    ini_string_cache_t launcher;
    ini_string_cache_t cpu_vendor;

    bool cpu_probed;
    ini_number_cache_t cpu_family;
    ini_number_cache_t cpu_model;

    bool hardware_probed;
    ini_string_cache_t gpu;
    ini_string_cache_t nic;
} ini_key_cache_t;

static ini_key_cache_t ini_cache;

static void ini_set_string(ini_string_cache_t *cache, const char *value)
{
    cache->probed = true;
    if (NULL == value || '\0' == value[0]) {
        cache->available = false;
        return;
    }
    cache->available = true;
    opal_string_copy(cache->value, value, sizeof(cache->value));
}

static void ini_set_lower(ini_string_cache_t *cache, const char *value)
{
    size_t i;

    ini_set_string(cache, value);
    if (cache->available) {
        for (i = 0; '\0' != cache->value[i]; ++i) {
            cache->value[i] = (char) tolower((unsigned char) cache->value[i]);
        }
    }
}

static void ini_set_number(ini_number_cache_t *cache, bool available, long long value)
{
    cache->probed = true;
    cache->available = available;
    cache->value = available ? value : 0;
}

/**********************************************************************
 * CPU probing
 **********************************************************************/

static const char *ini_machine(void);

#if defined(HAVE_CPUID_H) && (defined(__x86_64__) || defined(__i386__))
static void ini_probe_cpu_x86(void)
{
    unsigned int eax, ebx, ecx, edx;
    unsigned int family, model;
    char vendor_id[13];
    const char *vendor;

    if (!__get_cpuid(0, &eax, &ebx, &ecx, &edx)) {
        return;
    }
    memcpy(vendor_id, &ebx, 4);
    memcpy(vendor_id + 4, &edx, 4);
    memcpy(vendor_id + 8, &ecx, 4);
    vendor_id[12] = '\0';

    if (0 == strcmp(vendor_id, "GenuineIntel")) {
        vendor = "intel";
    } else if (0 == strcmp(vendor_id, "AuthenticAMD")) {
        vendor = "amd";
    } else {
        ini_set_lower(&ini_cache.cpu_vendor, vendor_id);
        return;
    }
    ini_set_string(&ini_cache.cpu_vendor, vendor);

    if (!__get_cpuid(1, &eax, &ebx, &ecx, &edx)) {
        return;
    }
    model = (eax >> 4) & 0xf;
    family = (eax >> 8) & 0xf;
    if (0x6 == family || 0xf == family) {
        model |= ((eax >> 16) & 0xf) << 4;
    }
    if (0xf == family) {
        family += (eax >> 20) & 0xff;
    }

    ini_set_number(&ini_cache.cpu_family, true, family);
    ini_set_number(&ini_cache.cpu_model, true, model);
}
#endif /* HAVE_CPUID_H && x86 */

/* Read MIDR_EL1 of the first CPU.  Returns true if both fields were found. */
static bool ini_read_arm_midr(unsigned int *implementer, unsigned int *part)
{
    FILE *fp;
    unsigned long long midr = 0;
    char line[256];
    bool have_implementer = false, have_part = false;

    fp = fopen("/sys/devices/system/cpu/cpu0/regs/identification/midr_el1", "r");
    if (NULL != fp) {
        if (1 == fscanf(fp, "%llx", &midr)) {
            fclose(fp);
            *implementer = (unsigned int) ((midr >> 24) & 0xff);
            *part = (unsigned int) ((midr >> 4) & 0xfff);
            return true;
        }
        fclose(fp);
    }

    /* Older kernels: use the fields of the first CPU in /proc/cpuinfo */
    fp = fopen("/proc/cpuinfo", "r");
    if (NULL == fp) {
        return false;
    }
    while (NULL != fgets(line, sizeof(line), fp) && !(have_implementer && have_part)) {
        char *colon = strchr(line, ':');
        unsigned long value;

        if (NULL == colon) {
            continue;
        }
        value = strtoul(colon + 1, NULL, 0);
        if (0 == strncmp(line, "CPU implementer", 15)) {
            *implementer = (unsigned int) value;
            have_implementer = true;
        } else if (0 == strncmp(line, "CPU part", 8)) {
            *part = (unsigned int) value;
            have_part = true;
        }
    }
    fclose(fp);

    return have_implementer && have_part;
}

static void ini_probe_cpu_arm(void)
{
    unsigned int implementer = 0, part = 0;
    char vendor[INI_STR_LEN];

    if (!ini_read_arm_midr(&implementer, &part)) {
        return;
    }
    /* The Arm implementer is the vendor (0x41 is Arm, 0x4e is NVIDIA,
       ...) and the part number is the model; there is no family. */
    snprintf(vendor, sizeof(vendor), "0x%x", implementer);
    ini_set_string(&ini_cache.cpu_vendor, vendor);
    ini_set_number(&ini_cache.cpu_model, true, part);
}

static void ini_probe_cpu(void)
{
    const char *machine;

    if (ini_cache.cpu_probed) {
        return;
    }
    ini_cache.cpu_probed = true;

    machine = ini_machine();
    if (0 == strcmp(machine, "x86_64") || 0 == strcmp(machine, "i386")) {
#if defined(HAVE_CPUID_H) && (defined(__x86_64__) || defined(__i386__))
        ini_probe_cpu_x86();
#endif
    } else if (0 == strcmp(machine, "aarch64")) {
        ini_probe_cpu_arm();
    }

    /* Whatever was not found is "unknown" for the string keys and
       unavailable for the numeric ones */
    if (!ini_cache.cpu_vendor.available) {
        ini_set_string(&ini_cache.cpu_vendor, "unknown");
    }
    if (!ini_cache.cpu_family.probed) {
        ini_set_number(&ini_cache.cpu_family, false, 0);
    }
    if (!ini_cache.cpu_model.probed) {
        ini_set_number(&ini_cache.cpu_model, false, 0);
    }
}

/**********************************************************************
 * uname() based keys
 **********************************************************************/

static const char *ini_machine(void)
{
    if (!ini_cache.machine.probed) {
#ifdef HAVE_SYS_UTSNAME_H
        struct utsname name;

        if (0 == uname(&name)) {
            ini_set_lower(&ini_cache.machine, name.machine);
            /* Normalize the names used by some operating systems */
            if (0 == strcmp(ini_cache.machine.value, "amd64")) {
                ini_set_string(&ini_cache.machine, "x86_64");
            } else if (0 == strcmp(ini_cache.machine.value, "arm64")) {
                ini_set_string(&ini_cache.machine, "aarch64");
            } else if (0 == strcmp(ini_cache.machine.value, "i486")
                       || 0 == strcmp(ini_cache.machine.value, "i586")
                       || 0 == strcmp(ini_cache.machine.value, "i686")) {
                ini_set_string(&ini_cache.machine, "i386");
            }
        }
#endif
        if (!ini_cache.machine.available) {
            ini_set_string(&ini_cache.machine, "unknown");
        }
    }
    return ini_cache.machine.value;
}

static const char *ini_os(void)
{
    if (!ini_cache.os.probed) {
#ifdef HAVE_SYS_UTSNAME_H
        struct utsname name;

        if (0 == uname(&name)) {
            ini_set_string(&ini_cache.os, name.sysname);
        }
#endif
        if (!ini_cache.os.available) {
            ini_set_string(&ini_cache.os, "unknown");
        }
    }
    return ini_cache.os.value;
}

/**********************************************************************
 * environment based keys
 **********************************************************************/

static const char *ini_launcher(void)
{
    if (!ini_cache.launcher.probed) {
        const char *name = "none";

        if (NULL != getenv("SLURM_JOB_ID") || NULL != getenv("SLURM_JOBID")) {
            name = "slurm";
        } else if (NULL != getenv("PBS_JOBID")) {
            name = "pbs";
        } else if (NULL != getenv("LSB_JOBID")) {
            name = "lsf";
        } else if (NULL != getenv("FLUX_JOB_ID") || NULL != getenv("FLUX_URI")) {
            name = "flux";
        } else if (NULL != getenv("SGE_ROOT") && NULL != getenv("JOB_ID")) {
            name = "sge";
        }
        ini_set_string(&ini_cache.launcher, name);
    }
    return ini_cache.launcher.value;
}

/**********************************************************************
 * hardware presence: "gpu" and "nic"
 *
 * Nothing is loaded and no device is opened: only the directory
 * listings and a few small files of sysfs are read.  What is reported
 * is the presence of the hardware, which is not necessarily what the
 * MPI library ends up using (for instance when the accelerator
 * component is excluded).
 **********************************************************************/

/* Prefix of the paths below: "" unless changed for testing */
static char ini_fs_root[512] = "";

void mca_base_ini_set_fs_root(const char *root)
{
    if (NULL == root || ('/' == root[0] && '\0' == root[1])) {
        ini_fs_root[0] = '\0';
    } else {
        opal_string_copy(ini_fs_root, root, sizeof(ini_fs_root));
    }
    mca_base_ini_keys_reset();
}

static void ini_fs_path(char *buffer, size_t length, const char *path)
{
    snprintf(buffer, length, "%s%s", ini_fs_root, path);
}

static bool ini_fs_exists(const char *path)
{
    char full[1024];

#ifdef HAVE_SYS_STAT_H
    struct stat info;

    ini_fs_path(full, sizeof(full), path);
    return 0 == stat(full, &info);
#else
    (void) full;
    (void) path;
    return false;
#endif
}

/* Read the first line of a small file (without the end of line) */
static bool ini_fs_read_line(const char *path, char *line, size_t length)
{
    char full[1024];
    FILE *fp;
    size_t len;

    ini_fs_path(full, sizeof(full), path);
    fp = fopen(full, "r");
    if (NULL == fp) {
        return false;
    }
    if (NULL == fgets(line, (int) length, fp)) {
        fclose(fp);
        return false;
    }
    fclose(fp);
    len = strlen(line);
    while (len > 0 && ('\n' == line[len - 1] || '\r' == line[len - 1])) {
        line[--len] = '\0';
    }
    return true;
}

/* Read a number written as "0x10de" (the format of the PCI files in sysfs) */
static bool ini_fs_read_hex(const char *path, unsigned long *value)
{
    char line[64], *end;

    if (!ini_fs_read_line(path, line, sizeof(line)) || '\0' == line[0]) {
        return false;
    }
    errno = 0;
    *value = strtoul(line, &end, 16);
    return 0 == errno && end != line;
}

/*
 * Call "visit" for each entry of a directory that does not start
 * with a dot.  Returns false if the directory cannot be read.
 */
typedef void (*ini_dir_visitor_t)(const char *name, void *context);

static bool ini_fs_scan(const char *path, ini_dir_visitor_t visit, void *context)
{
#ifdef HAVE_DIRENT_H
    char full[1024];
    DIR *dir;
    struct dirent *entry;

    ini_fs_path(full, sizeof(full), path);
    dir = opendir(full);
    if (NULL == dir) {
        return false;
    }
    while (NULL != (entry = readdir(dir))) {
        if ('.' != entry->d_name[0]) {
            visit(entry->d_name, context);
        }
    }
    closedir(dir);
    return true;
#else
    (void) path;
    (void) visit;
    (void) context;
    return false;
#endif
}

typedef struct {
    int nvidia, amd, intel;
} ini_gpu_count_t;

static void ini_visit_pci(const char *name, void *context)
{
    ini_gpu_count_t *counts = (ini_gpu_count_t *) context;
    char path[256];
    unsigned long pci_class, vendor;

    snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/class", name);
    if (!ini_fs_read_hex(path, &pci_class)) {
        return;
    }
    /* Display controllers (VGA, 3D, other) and processing accelerators */
    if (0x03 != (pci_class >> 16) && 0x12 != (pci_class >> 16)) {
        return;
    }
    snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/vendor", name);
    if (!ini_fs_read_hex(path, &vendor)) {
        return;
    }
    switch (vendor) {
    case 0x10de:
        ++counts->nvidia;
        break;
    case 0x1002:
        ++counts->amd;
        break;
    case 0x8086:
        ++counts->intel;
        break;
    default:
        break;
    }
}

static void ini_visit_count_nvidia_node(const char *name, void *context)
{
    /* /dev/nvidia0, /dev/nvidia1, ...: but not nvidiactl, nvidia-uvm, ... */
    if (0 == strncmp(name, "nvidia", 6) && isdigit((unsigned char) name[6])) {
        ++*(int *) context;
    }
}

static void ini_visit_count_render_node(const char *name, void *context)
{
    if (0 == strncmp(name, "renderD", 7)) {
        ++*(int *) context;
    }
}

/* Add "kind" to a comma-separated list, if "present" */
static void ini_append_kind(char *list, size_t length, bool present, const char *kind)
{
    size_t used = strlen(list);

    if (present) {
        snprintf(list + used, length - used, "%s%s", (0 == used) ? "" : ",", kind);
    }
}

static void ini_probe_gpu(void)
{
    ini_gpu_count_t counts = {0, 0, 0};
    char list[INI_STR_LEN] = "";

    if (!ini_fs_scan("/sys/bus/pci/devices", ini_visit_pci, &counts)) {
        /* No PCI information (for instance sysfs is not mounted): look
           for the device nodes of the drivers */
        if (ini_fs_exists("/dev/nvidiactl") || ini_fs_exists("/proc/driver/nvidia")) {
            (void) ini_fs_scan("/dev", ini_visit_count_nvidia_node, &counts.nvidia);
        }
        if (ini_fs_exists("/dev/kfd")) {
            (void) ini_fs_scan("/dev/dri", ini_visit_count_render_node, &counts.amd);
        }
    }

    /* The vendors that are present, in a fixed order */
    ini_append_kind(list, sizeof(list), counts.nvidia > 0, "nvidia");
    ini_append_kind(list, sizeof(list), counts.amd > 0, "amd");
    ini_append_kind(list, sizeof(list), counts.intel > 0, "intel");
    if ('\0' == list[0]) {
        snprintf(list, sizeof(list), "none");
    }
    ini_set_string(&ini_cache.gpu, list);
}

typedef struct {
    int mlx5, efa, cxi, other_ib, eth;
} ini_nic_count_t;

static void ini_visit_infiniband(const char *name, void *context)
{
    ini_nic_count_t *counts = (ini_nic_count_t *) context;

    if (0 == strncmp(name, "mlx5", 4)) {
        ++counts->mlx5;
    } else if (0 == strncmp(name, "efa", 3)) {
        ++counts->efa;
    } else {
        ++counts->other_ib;
    }
}

static void ini_visit_cxi(const char *name, void *context)
{
    if (0 == strncmp(name, "cxi", 3)) {
        ++((ini_nic_count_t *) context)->cxi;
    }
}

static void ini_visit_net(const char *name, void *context)
{
    char path[256];

    if (0 == strcmp(name, "lo")) {
        return;
    }
    /* Only the interfaces that sit on a bus: not bridges, bonds, veth... */
    snprintf(path, sizeof(path), "/sys/class/net/%s/device", name);
    if (ini_fs_exists(path)) {
        ++((ini_nic_count_t *) context)->eth;
    }
}

static void ini_probe_nic(void)
{
    ini_nic_count_t counts = {0, 0, 0, 0, 0};
    char list[INI_STR_LEN] = "";

    (void) ini_fs_scan("/sys/class/infiniband", ini_visit_infiniband, &counts);
    (void) ini_fs_scan("/sys/class/cxi", ini_visit_cxi, &counts);
    (void) ini_fs_scan("/sys/class/net", ini_visit_net, &counts);

    /* The kinds that are present, in a fixed order */
    ini_append_kind(list, sizeof(list), counts.cxi > 0, "cxi");
    ini_append_kind(list, sizeof(list), counts.efa > 0, "efa");
    ini_append_kind(list, sizeof(list), counts.mlx5 > 0, "mlx5");
    ini_append_kind(list, sizeof(list), counts.other_ib > 0, "ib");
    ini_append_kind(list, sizeof(list), counts.eth > 0, "eth");
    if ('\0' == list[0]) {
        snprintf(list, sizeof(list), "none");
    }
    ini_set_string(&ini_cache.nic, list);
}

static void ini_probe_hardware(void)
{
    if (ini_cache.hardware_probed) {
        return;
    }
    ini_cache.hardware_probed = true;
    ini_probe_gpu();
    ini_probe_nic();
}

/**********************************************************************
 * accelerator models
 **********************************************************************/

typedef struct {
    unsigned int vendor_id;
    unsigned int device_id;
    const char *name;
} ini_accelerator_model_t;

/* PCI identifiers of the data center accelerators (see pci.ids) */
static const ini_accelerator_model_t ini_accelerator_models[] = {
    /* NVIDIA */
    {0x10de, 0x1db1, "v100"},   {0x10de, 0x1db4, "v100"},   {0x10de, 0x1db5, "v100"},
    {0x10de, 0x1db6, "v100"},   {0x10de, 0x1eb8, "t4"},     {0x10de, 0x20b0, "a100"},
    {0x10de, 0x20b2, "a100"},   {0x10de, 0x20b5, "a100"},   {0x10de, 0x20f1, "a100"},
    {0x10de, 0x20b7, "a30"},    {0x10de, 0x2235, "a40"},    {0x10de, 0x2236, "a10"},
    {0x10de, 0x2321, "h100"},   {0x10de, 0x2330, "h100"},   {0x10de, 0x2331, "h100"},
    {0x10de, 0x2335, "h200"},   {0x10de, 0x2336, "h200"},   {0x10de, 0x2342, "gh200"},
    {0x10de, 0x26b5, "l40"},    {0x10de, 0x26b9, "l40s"},   {0x10de, 0x27b8, "l4"},
    {0x10de, 0x2901, "b200"},   {0x10de, 0x2941, "gb200"},
    /* AMD */
    {0x1002, 0x738c, "mi100"},  {0x1002, 0x7408, "mi250x"}, {0x1002, 0x740c, "mi250x"},
    {0x1002, 0x740f, "mi210"},  {0x1002, 0x74a0, "mi300a"}, {0x1002, 0x74a1, "mi300x"},
    {0x1002, 0x74a5, "mi325x"}, {0x1002, 0x75a0, "mi350x"}, {0x1002, 0x75a3, "mi355x"},
    /* Intel */
    {0x8086, 0x0bd5, "pvc1550"}, {0x8086, 0x0bda, "pvc1100"},
    {0, 0, NULL}};

const char *mca_base_ini_accelerator_model(unsigned int vendor_id, unsigned int device_id)
{
    for (const ini_accelerator_model_t *model = ini_accelerator_models; NULL != model->name;
         ++model) {
        if (model->vendor_id == vendor_id && model->device_id == device_id) {
            return model->name;
        }
    }
    return NULL;
}

int mca_base_ini_pci_ids(unsigned int domain, unsigned int bus, unsigned int device,
                         unsigned int function, unsigned int *vendor_id, unsigned int *device_id)
{
    char path[256];
    unsigned long vendor, identifier;

    snprintf(path, sizeof(path), "/sys/bus/pci/devices/%04x:%02x:%02x.%x/vendor", domain, bus,
             device, function);
    if (!ini_fs_read_hex(path, &vendor)) {
        return OPAL_ERR_NOT_FOUND;
    }
    snprintf(path, sizeof(path), "/sys/bus/pci/devices/%04x:%02x:%02x.%x/device", domain, bus,
             device, function);
    if (!ini_fs_read_hex(path, &identifier)) {
        return OPAL_ERR_NOT_FOUND;
    }
    *vendor_id = (unsigned int) vendor;
    *device_id = (unsigned int) identifier;
    return OPAL_SUCCESS;
}

typedef struct {
    unsigned int vendor_id;
    int count;
    /** Name of the lowest PCI address found, for a stable choice */
    char first[64];
} ini_pci_accelerators_t;

static void ini_visit_pci_accelerators(const char *name, void *context)
{
    ini_pci_accelerators_t *found = (ini_pci_accelerators_t *) context;
    char path[256];
    unsigned long pci_class, vendor;

    snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/class", name);
    if (!ini_fs_read_hex(path, &pci_class) || (0x03 != (pci_class >> 16) && 0x12 != (pci_class >> 16))) {
        return;
    }
    snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/vendor", name);
    if (!ini_fs_read_hex(path, &vendor) || vendor != found->vendor_id) {
        return;
    }
    if (0 == found->count || strcmp(name, found->first) < 0) {
        opal_string_copy(found->first, name, sizeof(found->first));
    }
    ++found->count;
}

int mca_base_ini_pci_accelerators(unsigned int vendor_id, int *count, unsigned int *device_id)
{
    ini_pci_accelerators_t found = {vendor_id, 0, ""};
    unsigned long identifier;
    char path[256];

    *count = 0;
    if (!ini_fs_scan("/sys/bus/pci/devices", ini_visit_pci_accelerators, &found)
        || 0 == found.count) {
        return OPAL_ERR_NOT_FOUND;
    }
    *count = found.count;
    snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/device", found.first);
    if (!ini_fs_read_hex(path, &identifier)) {
        return OPAL_ERR_NOT_FOUND;
    }
    *device_id = (unsigned int) identifier;
    return OPAL_SUCCESS;
}

/**********************************************************************
 * the probes of the keys, and their registration
 **********************************************************************/

/* A probe hands over its value as a string or as a number, according to
   the type the key was registered with; OPAL_ERR_NOT_FOUND means that
   there is no value on this system. */

static int ini_give_string(const char *value, const char **string_value)
{
    if (NULL == value || '\0' == value[0]) {
        return OPAL_ERR_NOT_FOUND;
    }
    *string_value = value;
    return OPAL_SUCCESS;
}

static int ini_give_number(const ini_number_cache_t *cache, long long *number_value)
{
    if (!cache->available) {
        return OPAL_ERR_NOT_FOUND;
    }
    *number_value = cache->value;
    return OPAL_SUCCESS;
}

static int ini_probe_machine(void *context, const char **string_value, long long *number_value)
{
    (void) context;
    (void) number_value;
    return ini_give_string(ini_machine(), string_value);
}

static int ini_probe_os(void *context, const char **string_value, long long *number_value)
{
    (void) context;
    (void) number_value;
    return ini_give_string(ini_os(), string_value);
}

static int ini_probe_host(void *context, const char **string_value, long long *number_value)
{
    (void) context;
    (void) number_value;
    return ini_give_string(opal_process_info.nodename, string_value);
}

static int ini_probe_launcher_key(void *context, const char **string_value,
                                  long long *number_value)
{
    (void) context;
    (void) number_value;
    return ini_give_string(ini_launcher(), string_value);
}

static int ini_probe_cpu_vendor(void *context, const char **string_value, long long *number_value)
{
    (void) context;
    (void) number_value;
    ini_probe_cpu();
    return ini_give_string(ini_cache.cpu_vendor.value, string_value);
}

/* One probe for the numeric fields of the CPU: the context is the
   address of the field in the cache */
static int ini_probe_cpu_number(void *context, const char **string_value, long long *number_value)
{
    (void) string_value;
    ini_probe_cpu();
    return ini_give_number((const ini_number_cache_t *) context, number_value);
}

static int ini_probe_gpu_name(void *context, const char **string_value, long long *number_value)
{
    (void) context;
    (void) number_value;
    ini_probe_hardware();
    return ini_give_string(ini_cache.gpu.value, string_value);
}

static int ini_probe_nic_name(void *context, const char **string_value, long long *number_value)
{
    (void) context;
    (void) number_value;
    ini_probe_hardware();
    return ini_give_string(ini_cache.nic.value, string_value);
}

/* The size of the job as the launcher tells it in the environment of
   the process.  If it does not, the value is not known yet: it will
   be registered once PMIx is initialized.  The context is the name of
   the variable. */
static int ini_probe_env_number(void *context, const char **string_value, long long *number_value)
{
    const char *env = getenv((const char *) context);
    char *end;
    long long value;

    (void) string_value;
    /* Without it the value is not known yet: PMIx tells it later */
    if (NULL == env || '\0' == env[0]) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    errno = 0;
    value = strtoll(env, &end, 10);
    if (0 != errno || '\0' != *end || value <= 0) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    *number_value = value;
    return OPAL_SUCCESS;
}

static char ini_env_ppn[] = "OMPI_COMM_WORLD_LOCAL_SIZE";
static char ini_env_job_size[] = "OMPI_COMM_WORLD_SIZE";

typedef struct {
    const char *name;
    mca_base_ini_key_type_t type;
    mca_base_ini_key_probe_fn_t probe;
    void *context;
} ini_builtin_key_t;

void mca_base_ini_probes_register(void)
{
    const ini_builtin_key_t builtin[] = {
        {"machine", MCA_BASE_INI_KEY_STRING, ini_probe_machine, NULL},
        {"os", MCA_BASE_INI_KEY_STRING, ini_probe_os, NULL},
        {"host", MCA_BASE_INI_KEY_STRING, ini_probe_host, NULL},
        {"launcher", MCA_BASE_INI_KEY_STRING, ini_probe_launcher_key, NULL},
        {"cpu_vendor", MCA_BASE_INI_KEY_STRING, ini_probe_cpu_vendor, NULL},
        {"cpu_family", MCA_BASE_INI_KEY_NUMBER, ini_probe_cpu_number, &ini_cache.cpu_family},
        {"cpu_model", MCA_BASE_INI_KEY_NUMBER, ini_probe_cpu_number, &ini_cache.cpu_model},
        {"gpu", MCA_BASE_INI_KEY_LIST, ini_probe_gpu_name, NULL},
        {"nic", MCA_BASE_INI_KEY_LIST, ini_probe_nic_name, NULL},
        /* The environment of mpirun tells them early; without it, PMIx registers them later */
        {"ppn", MCA_BASE_INI_KEY_NUMBER, ini_probe_env_number, ini_env_ppn},
        {"job_size", MCA_BASE_INI_KEY_NUMBER, ini_probe_env_number, ini_env_job_size},
        {NULL, MCA_BASE_INI_KEY_STRING, NULL, NULL}};

    for (const ini_builtin_key_t *key = builtin; NULL != key->name; ++key) {
        (void) mca_base_ini_key_register_probe(key->name, key->type, key->probe, key->context);
    }
}

void mca_base_ini_probes_reset(void)
{
    memset(&ini_cache, 0, sizeof(ini_cache));
}

void mca_base_ini_probes_finalize(void)
{
    ini_fs_root[0] = '\0';
    mca_base_ini_probes_reset();
}
