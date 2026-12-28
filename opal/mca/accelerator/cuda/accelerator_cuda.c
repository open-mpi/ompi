/*
 * Copyright (c) 2024-2026 NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2014-2015 Intel, Inc.  All rights reserved.
 * Copyright (c) 2014      Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2014      Mellanox Technologies, Inc.
 *                         All rights reserved.
 * Copyright (c)           Amazon.com, Inc. or its affiliates.
 *                         All Rights reserved.
 * Copyright (c) 2024      The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"

#include <cuda.h>
#include <pthread.h>

#include "accelerator_cuda.h"
#include "opal/mca/accelerator/base/base.h"
#include "opal/mca/dl/base/base.h"
#include "opal/mca/rcache/rcache.h"
#include "opal/sys/atomic.h"
#include "opal/util/show_help.h"
#include "opal/util/proc.h"
#include "ompi/info/info_memkind.h"
/* Accelerator API's */
static int accelerator_cuda_check_addr(const void *addr, int *dev_id, uint64_t *flags);
static int accelerator_cuda_create_stream(int dev_id, opal_accelerator_stream_t **stream);

static int accelerator_cuda_create_event(int dev_id, opal_accelerator_event_t **event, bool enable_ipc);
static int accelerator_cuda_record_event(int dev_id, opal_accelerator_event_t *event, opal_accelerator_stream_t *stream);
static int accelerator_cuda_query_event(int dev_id, opal_accelerator_event_t *event);
static int accelerator_cuda_wait_event(int dev_id, opal_accelerator_event_t *event, opal_accelerator_stream_t *stream);

static int accelerator_cuda_memcpy_async(int dest_dev_id, int src_dev_id, void *dest, const void *src, size_t size,
                                  opal_accelerator_stream_t *stream, opal_accelerator_transfer_type_t type);
static int accelerator_cuda_memcpy(int dest_dev_id, int src_dev_id, void *dest, const void *src,
                            size_t size, opal_accelerator_transfer_type_t type);
static int accelerator_cuda_memmove_async(int dest_dev_id, int src_dev_id, void *dest, const void *src,
                                          size_t size, opal_accelerator_stream_t *stream,
                                          opal_accelerator_transfer_type_t type);
static int accelerator_cuda_memmove(int dest_dev_id, int src_dev_id, void *dest, const void *src, size_t size,
                             opal_accelerator_transfer_type_t type);
static int accelerator_cuda_mem_alloc(int dev_id, void **ptr, size_t size);
static int accelerator_cuda_mem_release(int dev_id, void *ptr);
static int accelerator_cuda_mem_alloc_stream(int dev_id, void **ptr, size_t size,
                                             opal_accelerator_stream_t *stream);
static int accelerator_cuda_mem_release_stream(int dev_id, void *ptr, opal_accelerator_stream_t *stream);
static int accelerator_cuda_get_address_range(int dev_id, const void *ptr, void **base,
                                              size_t *size);

static bool accelerator_cuda_is_ipc_enabled(void);
static int accelerator_cuda_get_ipc_handle(int dev_id, void *dev_ptr,
                                           opal_accelerator_ipc_handle_t *handle);
static int accelerator_cuda_import_ipc_handle(int dev_id, uint8_t ipc_handle[IPC_MAX_HANDLE_SIZE],
                                              opal_accelerator_ipc_handle_t *handle);
static int accelerator_cuda_open_ipc_handle(int dev_id, opal_accelerator_ipc_handle_t *handle,
                                            void **dev_ptr);
static int accelerator_cuda_compare_ipc_handles(uint8_t handle_1[IPC_MAX_HANDLE_SIZE],
                                                uint8_t handle_2[IPC_MAX_HANDLE_SIZE]);
static int accelerator_cuda_get_ipc_event_handle(opal_accelerator_event_t *event,
                                                 opal_accelerator_ipc_event_handle_t *handle);
static int accelerator_cuda_import_ipc_event_handle(uint8_t ipc_handle[IPC_MAX_HANDLE_SIZE],
                                                    opal_accelerator_ipc_event_handle_t *handle);
static int accelerator_cuda_open_ipc_event_handle(opal_accelerator_ipc_event_handle_t *handle,
                                                  opal_accelerator_event_t *event);

static int accelerator_cuda_host_register(int dev_id, void *ptr, size_t size);
static int accelerator_cuda_host_unregister(int dev_id, void *ptr);

static int accelerator_cuda_get_device(int *dev_id);
static int accelerator_cuda_get_device_pci_attr(int dev_id, opal_accelerator_pci_attr_t *pci_attr);
static int accelerator_cuda_device_can_access_peer( int *access, int dev1, int dev2);

static int accelerator_cuda_get_buffer_id(int dev_id, const void *addr, opal_accelerator_buffer_id_t *buf_id);

static int accelerator_cuda_sync_stream(opal_accelerator_stream_t *stream);
static int accelerator_cuda_get_num_devices(int *num_devices);
static int accelerator_cuda_get_mem_bw(int device, float *bw);
static void accelerator_cuda_get_memkind(ompi_memkind_t *memkind);

#define GET_STREAM(_stream) \
    ((_stream) == MCA_ACCELERATOR_STREAM_DEFAULT ? 0 : *((CUstream *) (_stream)->stream))

opal_accelerator_base_module_t opal_accelerator_cuda_module =
{
    accelerator_cuda_check_addr,

    accelerator_cuda_create_stream,
    accelerator_cuda_sync_stream,

    accelerator_cuda_create_event,
    accelerator_cuda_record_event,
    accelerator_cuda_query_event,
    accelerator_cuda_wait_event,

    accelerator_cuda_memcpy_async,
    accelerator_cuda_memcpy,
    accelerator_cuda_memmove_async,
    accelerator_cuda_memmove,
    accelerator_cuda_mem_alloc,
    accelerator_cuda_mem_release,
    accelerator_cuda_mem_alloc_stream,
    accelerator_cuda_mem_release_stream,
    accelerator_cuda_get_address_range,

    accelerator_cuda_is_ipc_enabled,
    accelerator_cuda_get_ipc_handle,
    accelerator_cuda_import_ipc_handle,
    accelerator_cuda_open_ipc_handle,
    accelerator_cuda_compare_ipc_handles,
    accelerator_cuda_get_ipc_event_handle,
    accelerator_cuda_import_ipc_event_handle,
    accelerator_cuda_open_ipc_event_handle,

    accelerator_cuda_host_register,
    accelerator_cuda_host_unregister,

    accelerator_cuda_get_device,
    accelerator_cuda_get_device_pci_attr,
    accelerator_cuda_device_can_access_peer,

    accelerator_cuda_get_buffer_id,

    accelerator_cuda_get_num_devices,
    accelerator_cuda_get_mem_bw,
    accelerator_cuda_get_memkind
};

static inline int opal_accelerator_cuda_delayed_init_check(void)
{
    if (OPAL_UNLIKELY(true != mca_accelerator_cuda_init_complete)) {
        return opal_accelerator_cuda_delayed_init();
    }
    return OPAL_SUCCESS;
}

static int accelerator_cuda_get_device_id(CUcontext mem_ctx) {
    /* query the device from the context */
    int dev_id = -1;
    CUdevice ptr_dev;
    cuCtxPushCurrent(mem_ctx);
    cuCtxGetDevice(&ptr_dev);
    for (int i = 0; i < opal_accelerator_cuda_num_devices; ++i) {
        CUdevice dev;
        cuDeviceGet(&dev, i);
        if (dev == ptr_dev) {
            dev_id = i;
            break;
        }
    }
    cuCtxPopCurrent(&mem_ctx);
    return dev_id;
}

static int accelerator_cuda_check_vmm(CUdeviceptr dbuf, CUmemorytype *mem_type,
                                      int *dev_id)
{
#if OPAL_CUDA_VMM_SUPPORT
    static int device_count = -1;
    CUmemAllocationProp prop;
    CUmemLocation location;
    CUresult result;
    unsigned long long flags;
    CUmemGenericAllocationHandle alloc_handle;

    if (device_count == -1) {
        result = cuDeviceGetCount(&device_count);
        if (result != CUDA_SUCCESS) {
            return 0;
        }
    }

    result = cuMemRetainAllocationHandle(&alloc_handle, (void*)dbuf);
    if (result != CUDA_SUCCESS) {
        return 0;
    }

    result = cuMemGetAllocationPropertiesFromHandle(&prop, alloc_handle);
    if (result != CUDA_SUCCESS) {
        cuMemRelease(alloc_handle);
        return 0;
    }

    if (prop.location.type == CU_MEM_LOCATION_TYPE_DEVICE) {
        *mem_type = CU_MEMORYTYPE_DEVICE;
        *dev_id  = prop.location.id;
        cuMemRelease(alloc_handle);
        return 1;
    }

    if (prop.location.type == CU_MEM_LOCATION_TYPE_HOST_NUMA) {
        /* check if device has access */
        for (int i = 0; i < device_count; i++) {
            location.type = CU_MEM_LOCATION_TYPE_DEVICE;
            location.id   = i;
            result = cuMemGetAccess(&flags, &location, dbuf);
            if ((CUDA_SUCCESS == result) &&
                (CU_MEM_ACCESS_FLAGS_PROT_READWRITE == flags)) {
                *mem_type = CU_MEMORYTYPE_DEVICE;
                *dev_id  = i;
                cuMemRelease(alloc_handle);
                return 1;
            }
        }
    }

    /* host must have access as device access possibility is exhausted */
    *mem_type = CU_MEMORYTYPE_HOST;
    *dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
    cuMemRelease(alloc_handle);
    return 1;

#endif

    return 0;
}

static int accelerator_cuda_check_mpool(CUdeviceptr dbuf, CUmemorytype *mem_type,
                                        int *dev_id)
{
#if OPAL_CUDA_VMM_SUPPORT
    static int device_count = -1;
    static int mpool_supported = -1;
    CUresult result;
    CUmemoryPool mpool;
    CUmemAccess_flags flags;
    CUmemLocation location;

    if (mpool_supported <= 0) {
        if (mpool_supported == -1) {
            if (device_count == -1) {
                result = cuDeviceGetCount(&device_count);
                if (result != CUDA_SUCCESS || (0 == device_count)) {
                    mpool_supported = 0;  /* never check again */
                    device_count = 0;
                    return 0;
                }
            }

            /* assume uniformity of devices */
            result = cuDeviceGetAttribute(&mpool_supported,
                    CU_DEVICE_ATTRIBUTE_MEMORY_POOLS_SUPPORTED, 0);
            if (result != CUDA_SUCCESS) {
                mpool_supported = 0;
            }
        }
        if (0 == mpool_supported) {
            return 0;
        }
    }

    result = cuPointerGetAttribute(&mpool, CU_POINTER_ATTRIBUTE_MEMPOOL_HANDLE,
                                   dbuf);
    if (CUDA_SUCCESS != result) {
        return 0;
    }

    /* check if device has access */
    for (int i = 0; i < device_count; i++) {
        location.type = CU_MEM_LOCATION_TYPE_DEVICE;
        location.id   = i;
        result = cuMemPoolGetAccess(&flags, mpool, &location);
        if ((CUDA_SUCCESS == result) &&
            (CU_MEM_ACCESS_FLAGS_PROT_READWRITE == flags)) {
            *mem_type = CU_MEMORYTYPE_DEVICE;
            *dev_id  = i;
            return 1;
        }
    }

    /* host must have access as device access possibility is exhausted */
    *mem_type = CU_MEMORYTYPE_HOST;
    *dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
    return 0;
#endif

    return 0;
}

static int accelerator_cuda_get_primary_context(CUdevice dev_id, CUcontext *pctx)
{
    CUresult result;
    unsigned int flags;
    int active;

    result =  cuDevicePrimaryCtxGetState(dev_id, &flags, &active);
    if (CUDA_SUCCESS != result) {
        return OPAL_ERROR;
    }

    if (active) {
        result = cuDevicePrimaryCtxRetain(pctx, dev_id);
        return OPAL_SUCCESS;
    }

    return OPAL_ERROR;
}

static int accelerator_cuda_check_addr(const void *addr, int *dev_id, uint64_t *flags)
{
    CUresult result;
    int is_vmm = 0;
    int is_mpool_ptr = 0;
    int vmm_dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
    int mpool_dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
    CUmemorytype vmm_mem_type = 0;
    CUmemorytype mpool_mem_type = 0;
    CUmemorytype mem_type = 0;
    CUdeviceptr dbuf = (CUdeviceptr) addr;
    CUcontext ctx = NULL, mem_ctx = NULL;
    *dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;

    if (NULL == addr || NULL == flags) {
        return OPAL_ERR_BAD_PARAM;
    }

    *flags = 0;

#if OPAL_CUDA_GET_ATTRIBUTES
    uint32_t is_managed = 0;
    /* With CUDA 7.0, we can get multiple attributes with a single call */
    CUpointer_attribute attributes[3] = {CU_POINTER_ATTRIBUTE_MEMORY_TYPE,
                                         CU_POINTER_ATTRIBUTE_CONTEXT,
                                         CU_POINTER_ATTRIBUTE_IS_MANAGED};
    void *attrdata[] = {(void *) &mem_type, (void *) &mem_ctx, (void *) &is_managed};

    result = cuPointerGetAttributes(3, attributes, attrdata, dbuf);
    OPAL_OUTPUT_VERBOSE((101, opal_accelerator_base_framework.framework_output,
                         "dbuf=%p, mem_type=%d, mem_ctx=%p, is_managed=%d, result=%d", (void *) dbuf,
                         (int) mem_type, (void *) mem_ctx, is_managed, result));

    /* Mark unified memory buffers with a flag.  This will allow all unified
     * memory to be forced through host buffers.  Note that this memory can
     * be either host or device so we need to set this flag prior to that check. */
    if (1 == is_managed) {
        *flags |= MCA_ACCELERATOR_FLAGS_UNIFIED_MEMORY;
    }
    if (CUDA_SUCCESS != result) {
        /* If cuda is not initialized, assume it is a host buffer. It can also
         * return invalid value if the ptr was not allocated by, mapped by,
         * or registered with a CUcontext */
        if (CUDA_ERROR_NOT_INITIALIZED == result || CUDA_ERROR_INVALID_VALUE == result) {
            return 0;
        } else {
            return OPAL_ERROR;
        }
    }

    if (CU_MEMORYTYPE_DEVICE == mem_type && NULL != mem_ctx) {
        result = cuCtxGetCurrent(&ctx);
        if (OPAL_UNLIKELY(NULL == ctx)) {
            cuCtxSetCurrent(mem_ctx);
        }
        return 1;
    }

    /* cuPointerGetAttributes succeeds with mem_type left at 0 for a pointer
     * CUDA recognizes but cannot classify, which is what a plain host
     * allocation looks like once CUDA has been initialized.  Neither the VMM
     * nor the mempool probe below can reclassify such a pointer, so return
     * before paying for them. */
    if (0 == mem_type) {
        return 0;
    }

    is_vmm = accelerator_cuda_check_vmm(dbuf, &vmm_mem_type, &vmm_dev_id);
    is_mpool_ptr = accelerator_cuda_check_mpool(dbuf, &mpool_mem_type, &mpool_dev_id);

    if (CU_MEMORYTYPE_HOST == mem_type) {
        if (is_vmm && (vmm_mem_type == CU_MEMORYTYPE_DEVICE)) {
            mem_type = CU_MEMORYTYPE_DEVICE;
            *dev_id = vmm_dev_id;
        } else if (is_mpool_ptr && (mpool_mem_type == CU_MEMORYTYPE_DEVICE)) {
            mem_type = CU_MEMORYTYPE_DEVICE;
            *dev_id = mpool_dev_id;
        } else {
            /* Host memory, nothing to do here */
            return 0;
        }
    } else {
        if (is_vmm) {
            *dev_id = vmm_dev_id;
        } else if (is_mpool_ptr) {
            *dev_id = mpool_dev_id;
        } else {
            /* query the device from the context */
            *dev_id = accelerator_cuda_get_device_id(mem_ctx);
        }
    }
#else /* OPAL_CUDA_GET_ATTRIBUTES */
    result = cuPointerGetAttribute(&mem_type, CU_POINTER_ATTRIBUTE_MEMORY_TYPE, dbuf);
    if (CUDA_SUCCESS != result) {
        /* If cuda is not initialized, assume it is a host buffer. */
        if (CUDA_ERROR_NOT_INITIALIZED == result) {
            return 0;
        } else {
            return OPAL_ERROR;
        }
    }

    is_vmm = accelerator_cuda_check_vmm(dbuf, &vmm_mem_type, &vmm_dev_id);
    is_mpool_ptr = accelerator_cuda_check_mpool(dbuf, &mpool_mem_type, &mpool_dev_id);

    if (CU_MEMORYTYPE_HOST == mem_type) {
        if (is_vmm && (vmm_mem_type == CU_MEMORYTYPE_DEVICE)) {
            mem_type = CU_MEMORYTYPE_DEVICE;
            *dev_id = vmm_dev_id;
        } else if (is_mpool_ptr && (mpool_mem_type == CU_MEMORYTYPE_DEVICE)) {
            mem_type = CU_MEMORYTYPE_DEVICE;
            *dev_id = mpool_dev_id;
        } else {
            /* Host memory, nothing to do here */
            return 0;
        }
    } else {
        if (is_vmm) {
            *dev_id = vmm_dev_id;
        } else if (is_mpool_ptr) {
            *dev_id = mpool_dev_id;
        } else {
            result = cuPointerGetAttribute(&mem_ctx,
                                           CU_POINTER_ATTRIBUTE_CONTEXT, dbuf);
            /* query the device from the context */
            *dev_id = accelerator_cuda_get_device_id(mem_ctx);
        }
    }
#endif /* OPAL_CUDA_GET_ATTRIBUTES */

    /* Must be a device pointer */
    assert(CU_MEMORYTYPE_DEVICE == mem_type);

    /* This piece of code was added in to handle in a case involving
     * OMP threads.  The user had initialized CUDA and then spawned
     * two threads.  The first thread had the CUDA context, but the
     * second thread did not.  We therefore had no context to act upon
     * and future CUDA driver calls would fail.  Therefore, if we have
     * GPU memory, but no context, get the context from the GPU memory
     * and set the current context to that.  It is rare that we will not
     * have a context. */
    result = cuCtxGetCurrent(&ctx);
    if (OPAL_UNLIKELY(NULL == ctx)) {
        if (CUDA_SUCCESS == result) {
#if !OPAL_CUDA_GET_ATTRIBUTES
            result = cuPointerGetAttribute(&mem_ctx, CU_POINTER_ATTRIBUTE_CONTEXT, dbuf);
            if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
                opal_output(0,
                            "CUDA: error calling cuPointerGetAttribute: "
                            "result=%d, ptr=%p aborting...",
                            result, addr);
                return OPAL_ERROR;
            }
#endif /* OPAL_CUDA_GET_ATTRIBUTES */
            if (is_vmm || is_mpool_ptr) {
                if (OPAL_SUCCESS ==
                        accelerator_cuda_get_primary_context(
                            is_vmm ? vmm_dev_id : mpool_dev_id, &mem_ctx)) {
                    /* As VMM/mempool allocations have no context associated
                     * with them, check if device primary context can be set */
                } else {
                    opal_output(0,
                                "CUDA: unable to set ctx with the given pointer"
                                "ptr=%p aborting...", addr);
                    return OPAL_ERROR;
                }
            }

            result = cuCtxSetCurrent(mem_ctx);
            if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
                opal_output(0,
                            "CUDA: error calling cuCtxSetCurrent: "
                            "result=%d, ptr=%p aborting...",
                            result, addr);
                return OPAL_ERROR;
            } else {
                OPAL_OUTPUT_VERBOSE(
                    (10, opal_accelerator_base_framework.framework_output, "CUDA: cuCtxSetCurrent passed: ptr=%p", addr));
            }
        } else {
            /* Print error and proceed */
            opal_output(0,
                        "CUDA: error calling cuCtxGetCurrent: "
                        "result=%d, ptr=%p aborting...",
                        result, addr);
            return OPAL_ERROR;
        }
    }

    /* WORKAROUND - There are times when the above code determines a pice of memory
     * is GPU memory, but it actually is not.  That has been seen on multi-GPU systems
     * with 6 or 8 GPUs on them. Therefore, we will do this extra check.  Note if we
     * made it this far, then the assumption at this point is we have GPU memory.
     * Unfotunately, this extra call is costing us another 100 ns almost doubling
     * the cost of this entire function. */
    if (OPAL_LIKELY(((CUDA_VERSION > 7000) ? 0 : 1))) {
        CUdeviceptr pbase;
        size_t psize;
        result = cuMemGetAddressRange(&pbase, &psize, dbuf);
        if (CUDA_SUCCESS != result) {
            opal_output_verbose(5, opal_accelerator_base_framework.framework_output,
                                "CUDA: cuMemGetAddressRange failed on this pointer: result=%d, buf=%p "
                                "Overriding check and setting to host pointer. ",
                                result, (void *) dbuf);
            /* This cannot be GPU memory if the previous call failed */
            return 0;
        }
    }
    /* First access on a device pointer finalizes CUDA support initialization. */
    (void)opal_accelerator_cuda_delayed_init_check();
    return 1;
}

static int accelerator_cuda_create_stream(int dev_id, opal_accelerator_stream_t **stream)
{
    CUresult result;
    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }
    *stream = (opal_accelerator_stream_t*)OBJ_NEW(opal_accelerator_cuda_stream_t);
    if (NULL == *stream) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    (*stream)->stream = malloc(sizeof(CUstream));
    if (NULL == (*stream)->stream) {
        OBJ_RELEASE(*stream);
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    result = cuStreamCreate((*stream)->stream, 0);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuStreamCreate failed", true,
                       OPAL_PROC_MY_HOSTNAME, result);
        free((*stream)->stream);
        OBJ_RELEASE(*stream);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}

static void opal_accelerator_cuda_stream_destruct(opal_accelerator_cuda_stream_t *stream)
{
    CUresult result;

    if (MCA_ACCELERATOR_STREAM_DEFAULT != (opal_accelerator_stream_t *)stream &&
        NULL != stream->base.stream) {
        result = cuStreamDestroy(*(CUstream *)stream->base.stream);
        if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
            opal_show_help("help-accelerator-cuda.txt", "cuStreamDestroy failed", true,
                           result);
        }
        free(stream->base.stream);
    }
}

OBJ_CLASS_INSTANCE(
    opal_accelerator_cuda_stream_t,
    opal_accelerator_stream_t,
    NULL,
    opal_accelerator_cuda_stream_destruct);

static int accelerator_cuda_create_event(int dev_id, opal_accelerator_event_t **event, bool enable_ipc)
{
    CUresult result;
    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    *event = (opal_accelerator_event_t*)OBJ_NEW(opal_accelerator_cuda_event_t);
    if (NULL == *event) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    (*event)->event = malloc(sizeof(CUevent));
    if (NULL == (*event)->event) {
        OBJ_RELEASE(*event);
        return OPAL_ERR_OUT_OF_RESOURCE;
    }
    result = cuEventCreate((*event)->event, enable_ipc ? CU_EVENT_DISABLE_TIMING|CU_EVENT_INTERPROCESS :
			   CU_EVENT_DISABLE_TIMING);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuEventCreate failed", true,
                       OPAL_PROC_MY_HOSTNAME, result);
        free((*event)->event);
        OBJ_RELEASE(*event);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}

static void opal_accelerator_cuda_event_destruct(opal_accelerator_cuda_event_t *event)
{
    CUresult result;
    if (NULL != event->base.event) {
        result = cuEventDestroy(*(CUevent *)event->base.event);
        if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
            opal_show_help("help-accelerator-cuda.txt", "cuEventDestroy failed", true,
                           result);
        }
        free(event->base.event);
    }
}

OBJ_CLASS_INSTANCE(
    opal_accelerator_cuda_event_t,
    opal_accelerator_event_t,
    NULL,
    opal_accelerator_cuda_event_destruct);

static int accelerator_cuda_record_event(int dev_id, opal_accelerator_event_t *event, opal_accelerator_stream_t *stream)
{
    CUresult result;

    if ((MCA_ACCELERATOR_STREAM_DEFAULT != stream &&
        (NULL == stream || NULL == stream->stream)) ||
        NULL == event) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuEventRecord(*(CUevent *)event->event, GET_STREAM(stream));
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuEventRecord failed", true,
                       OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}

static int accelerator_cuda_query_event(int dev_id, opal_accelerator_event_t *event)
{
    CUresult result;

    if (NULL == event) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuEventQuery(*(CUevent *)event->event);
    switch (result) {
        case CUDA_SUCCESS:
            {
                return OPAL_SUCCESS;
                break;
            }
        case CUDA_ERROR_NOT_READY:
            {
                return OPAL_ERR_RESOURCE_BUSY;
                break;
            }
        default:
            {
                opal_show_help("help-accelerator-cuda.txt", "cuEventQuery failed", true,
                               result);
                return OPAL_ERROR;
            }
    }
}
static int accelerator_cuda_wait_event(int dev_id, opal_accelerator_event_t *event, opal_accelerator_stream_t *stream)
{
    return OPAL_ERR_NOT_IMPLEMENTED;
}

static int accelerator_cuda_memcpy_async(int dest_dev_id, int src_dev_id, void *dest, const void *src, size_t size,
                                  opal_accelerator_stream_t *stream, opal_accelerator_transfer_type_t type)
{
    CUresult result;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if ((MCA_ACCELERATOR_STREAM_DEFAULT != stream && NULL == stream) ||
        NULL == dest || NULL == src || size < 0) {
        return OPAL_ERR_BAD_PARAM;
    }
    if (0 == size) {
        return OPAL_SUCCESS;
    }

    result = cuMemcpyAsync((CUdeviceptr) dest, (CUdeviceptr) src, size, GET_STREAM(stream));
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemcpyAsync failed", true, dest, src,
                       size, result);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}

/*
 * GDRCopy fast path for small copies between host and device memory.
 *
 * A copy through the memcpy stream costs a cuMemcpyAsync and a
 * cuStreamSynchronize, several microseconds even for a few bytes. GDRCopy
 * maps device memory into the process through the GPU's BAR, so a small
 * copy becomes a CPU load or store. libgdrapi is opened at run time, so
 * nothing is needed at build time and a node without the gdrdrv driver
 * just keeps the stream path.
 *
 * Each device allocation is pinned and mapped once, on its first small
 * copy, and kept in a small cache keyed by its CUDA buffer ID. Buffer IDs
 * are never reused within a process, so a freed allocation can never be
 * mistaken for a new one at the same address. A freed allocation keeps
 * its pin, and with it BAR space, until it is released, so every cache
 * miss first releases the entries whose allocation is gone.
 *
 * The stream path copies on a blocking stream, which waits for work
 * still running on the legacy default stream. A CPU access through the
 * BAR does not, so unless accelerator_cuda_gdrcopy_sync_default_stream
 * is off, the legacy default stream is synchronized first, which keeps
 * the ordering of the stream path.
 */
typedef struct accelerator_cuda_gdr *accelerator_cuda_gdr_t;
typedef struct {
    unsigned long h;
} accelerator_cuda_gdr_mh_t;
/* gdr_info_v2_t from gdrapi.h 2.x */
typedef struct {
    uint64_t va;
    uint64_t mapped_size;
    uint32_t page_size;
    uint64_t tm_cycles;
    uint32_t cycles_per_ms;
    unsigned mapped : 1;
    unsigned wc_mapping : 1;
    int mapping_type;
} accelerator_cuda_gdr_info_t;

#define ACCELERATOR_CUDA_GDR_PAGE_SIZE (1UL << 16)
/* Each cache miss adds MISS_COST to a score that each hit lowers by one. When the
 * score passes MISS_LIMIT the working set does not fit the cache, and no new allocation is
 * pinned for BACKOFF_COPIES copies: a miss costs several ioctls, more than the copy saves. */
#define ACCELERATOR_CUDA_GDR_MISS_COST      16
#define ACCELERATOR_CUDA_GDR_MISS_LIMIT     512
#define ACCELERATOR_CUDA_GDR_BACKOFF_COPIES 8192

#define ACCELERATOR_CUDA_GDR_VERBOSE(level, ...)                                      \
    opal_output_verbose(level, opal_accelerator_base_framework.framework_output,      \
                        "CUDA: GDRCopy " __VA_ARGS__)

static struct {
    accelerator_cuda_gdr_t (*open)(void);
    int (*close)(accelerator_cuda_gdr_t g);
    int (*pin_buffer)(accelerator_cuda_gdr_t g, unsigned long addr, size_t size,
                      uint64_t p2p_token, uint32_t va_space, accelerator_cuda_gdr_mh_t *handle);
    int (*unpin_buffer)(accelerator_cuda_gdr_t g, accelerator_cuda_gdr_mh_t handle);
    int (*get_info)(accelerator_cuda_gdr_t g, accelerator_cuda_gdr_mh_t handle,
                    accelerator_cuda_gdr_info_t *info);
    int (*map)(accelerator_cuda_gdr_t g, accelerator_cuda_gdr_mh_t handle, void **va, size_t size);
    int (*unmap)(accelerator_cuda_gdr_t g, accelerator_cuda_gdr_mh_t handle, void *va, size_t size);
    int (*copy_to_mapping)(accelerator_cuda_gdr_mh_t handle, void *map_d_ptr, const void *h_ptr,
                           size_t size);
    int (*copy_from_mapping)(accelerator_cuda_gdr_mh_t handle, void *h_ptr, const void *map_d_ptr,
                             size_t size);
    void (*runtime_get_version)(int *major, int *minor);
} accelerator_cuda_gdr_fn;

typedef struct {
    unsigned long long buffer_id;
    accelerator_cuda_gdr_mh_t mh;
    /* device address and length of the pinned range, and its CPU mapping;
     * map is NULL when the allocation could not be pinned */
    uintptr_t pin_addr;
    size_t pin_len;
    uintptr_t va;
    size_t mapped_size;
    char *map;
    /* start of the allocation, to find out whether it still exists */
    uintptr_t alloc_start;
    /* value of the lookup clock at the last use, for LRU eviction */
    uint64_t last_use;
    /* copies running through the mapping, outside the lock */
    opal_atomic_int32_t users;
} accelerator_cuda_gdr_entry_t;

/* -1: not opened yet, 0: unavailable, 1: open. Written under the lock only; the unlocked
 * read in accelerator_cuda_gdr_copy() only short-cuts the 0 case, and every other value
 * takes the lock before anything else is looked at. */
static opal_atomic_int32_t accelerator_cuda_gdr_state = -1;
static opal_dl_handle_t *accelerator_cuda_gdr_dl = NULL;
static accelerator_cuda_gdr_t accelerator_cuda_gdr = NULL;
static opal_mutex_t accelerator_cuda_gdr_lock = OPAL_MUTEX_STATIC_INIT;
/* GDRCopy is not thread safe: mapping and unmapping any buffer changes state of the library
 * that every copy reads. Copies hold this shared, and pinning, mapping and their reverse hold
 * it exclusively. Taken after accelerator_cuda_gdr_lock when both are held. */
static pthread_rwlock_t accelerator_cuda_gdr_map_lock = PTHREAD_RWLOCK_INITIALIZER;
/* set once a flush of the GPUDirect RDMA writes that the user asked for has failed */
static opal_atomic_int32_t accelerator_cuda_gdr_flush_failed = 0;
static accelerator_cuda_gdr_entry_t accelerator_cuda_gdr_cache[OPAL_ACCELERATOR_CUDA_GDRCOPY_CACHE_MAX];
static int accelerator_cuda_gdr_ncached = 0;
static size_t accelerator_cuda_gdr_pinned_bytes = 0;
static uint64_t accelerator_cuda_gdr_clock = 0;
static uint64_t accelerator_cuda_gdr_backoff_until = 0;
static int accelerator_cuda_gdr_miss_score = 0;

/* Try one candidate library: it must have every function used here and report version 2.x,
 * the only ABI (gdr_info_v2_t, gdr_mh_t) known here, whatever its name says. On success the
 * library stays open and the function table is filled in. */
static int accelerator_cuda_gdr_try_library(const char *library)
{
    const char *names[] = {"gdr_open", "gdr_close", "gdr_pin_buffer", "gdr_unpin_buffer",
                           "gdr_get_info_v2", "gdr_map", "gdr_unmap", "gdr_copy_to_mapping",
                           "gdr_copy_from_mapping", "gdr_runtime_get_version"};
    void **fns[] = {(void **) &accelerator_cuda_gdr_fn.open, (void **) &accelerator_cuda_gdr_fn.close,
                    (void **) &accelerator_cuda_gdr_fn.pin_buffer,
                    (void **) &accelerator_cuda_gdr_fn.unpin_buffer,
                    (void **) &accelerator_cuda_gdr_fn.get_info, (void **) &accelerator_cuda_gdr_fn.map,
                    (void **) &accelerator_cuda_gdr_fn.unmap,
                    (void **) &accelerator_cuda_gdr_fn.copy_to_mapping,
                    (void **) &accelerator_cuda_gdr_fn.copy_from_mapping,
                    (void **) &accelerator_cuda_gdr_fn.runtime_get_version};
    char *err_msg = NULL;
    int major = 0, minor = 0;

    if (OPAL_SUCCESS != opal_dl_open(library, false, true, &accelerator_cuda_gdr_dl, &err_msg)) {
        ACCELERATOR_CUDA_GDR_VERBOSE(10, "cannot open %s (%s)", library,
                                     (NULL != err_msg) ? err_msg : "not found");
        return OPAL_ERR_NOT_AVAILABLE;
    }
    for (size_t i = 0; i < sizeof(names) / sizeof(names[0]); ++i) {
        if (OPAL_SUCCESS != opal_dl_lookup(accelerator_cuda_gdr_dl, names[i], fns[i], NULL)) {
            ACCELERATOR_CUDA_GDR_VERBOSE(10, "%s has no %s (GDRCopy 2.3 or later is needed)",
                                         library, names[i]);
            goto error;
        }
    }
    accelerator_cuda_gdr_fn.runtime_get_version(&major, &minor);
    if (2 != major) {
        ACCELERATOR_CUDA_GDR_VERBOSE(10, "%s is version %d.%d, only 2.x is supported", library,
                                     major, minor);
        goto error;
    }
    ACCELERATOR_CUDA_GDR_VERBOSE(10, "using %s, version %d.%d", library, major, minor);
    return OPAL_SUCCESS;

error:
    opal_dl_close(accelerator_cuda_gdr_dl);
    accelerator_cuda_gdr_dl = NULL;
    return OPAL_ERR_NOT_AVAILABLE;
}

static int accelerator_cuda_gdr_open(void)
{
    /* the versioned name first, then the development name */
    const char *libraries[] = {"libgdrapi.so.2", "libgdrapi.so", NULL};
    int rc = OPAL_ERR_NOT_AVAILABLE;

#if !OPAL_HAVE_DL_SUPPORT
    /* configured with --disable-dlopen: there is no dl framework to open libgdrapi with */
    ACCELERATOR_CUDA_GDR_VERBOSE(10, "not used: Open MPI was built without dlopen support");
    return OPAL_ERR_NOT_AVAILABLE;
#else
    if (NULL == opal_dl) {
        ACCELERATOR_CUDA_GDR_VERBOSE(10, "not used: no dl component is available");
        return OPAL_ERR_NOT_AVAILABLE;
    }
#endif
    for (int i = 0; NULL != libraries[i]; ++i) {
        rc = accelerator_cuda_gdr_try_library(libraries[i]);
        if (OPAL_SUCCESS == rc) {
            break;
        }
    }
    if (OPAL_SUCCESS != rc) {
        ACCELERATOR_CUDA_GDR_VERBOSE(10, "not used: no usable libgdrapi found");
        return OPAL_ERR_NOT_AVAILABLE;
    }
    /* gdr_open fails when the gdrdrv kernel driver is not loaded */
    accelerator_cuda_gdr = accelerator_cuda_gdr_fn.open();
    if (NULL == accelerator_cuda_gdr) {
        ACCELERATOR_CUDA_GDR_VERBOSE(10, "not used: gdr_open failed, is the gdrdrv driver "
                                     "loaded?");
        opal_dl_close(accelerator_cuda_gdr_dl);
        accelerator_cuda_gdr_dl = NULL;
        return OPAL_ERR_NOT_AVAILABLE;
    }
    ACCELERATOR_CUDA_GDR_VERBOSE(10, "in use for copies up to %zu bytes to and %zu bytes from "
                                 "device memory, %d allocations cached",
                                 opal_accelerator_cuda_gdrcopy_htod_limit,
                                 opal_accelerator_cuda_gdrcopy_dtoh_limit,
                                 opal_accelerator_cuda_gdrcopy_cache_size);
#if CUDA_VERSION < 11030
    if (opal_accelerator_cuda_gdrcopy_flush_writes) {
        accelerator_cuda_gdr_flush_failed = 1;
        opal_show_help("help-accelerator-cuda.txt", "GDRCopy flush not available", true,
                       OPAL_PROC_MY_HOSTNAME);
    }
#endif
    return OPAL_SUCCESS;
}

static void accelerator_cuda_gdr_release(accelerator_cuda_gdr_entry_t *entry)
{
    if (NULL != entry->map) {
        pthread_rwlock_wrlock(&accelerator_cuda_gdr_map_lock);
        accelerator_cuda_gdr_fn.unmap(accelerator_cuda_gdr, entry->mh, entry->map, entry->pin_len);
        accelerator_cuda_gdr_fn.unpin_buffer(accelerator_cuda_gdr, entry->mh);
        pthread_rwlock_unlock(&accelerator_cuda_gdr_map_lock);
        accelerator_cuda_gdr_pinned_bytes -= entry->pin_len;
        entry->map = NULL;
    }
}

/* Whether the allocation an entry was pinned for has been freed: the
 * address now belongs to no allocation, or to another one. */
static bool accelerator_cuda_gdr_entry_freed(const accelerator_cuda_gdr_entry_t *entry)
{
    CUpointer_attribute attr = CU_POINTER_ATTRIBUTE_BUFFER_ID;
    unsigned long long buffer_id = 0;
    void *value = &buffer_id;

    return CUDA_SUCCESS != cuPointerGetAttributes(1, &attr, &value, (CUdeviceptr) entry->alloc_start)
           || buffer_id != entry->buffer_id;
}

/* The 64 KB aligned range that has to be pinned to map an allocation. Device
 * allocations are often not aligned to the GPU page, and the driver only maps whole pages. */
static size_t accelerator_cuda_gdr_pin_len(uintptr_t start, size_t size)
{
    uintptr_t first = start & ~(ACCELERATOR_CUDA_GDR_PAGE_SIZE - 1);
    uintptr_t last = (start + size + ACCELERATOR_CUDA_GDR_PAGE_SIZE - 1)
                     & ~(ACCELERATOR_CUDA_GDR_PAGE_SIZE - 1);

    return last - first;
}

/* Pin and map the range of an entry. Called with accelerator_cuda_gdr_map_lock held
 * exclusively. */
static bool accelerator_cuda_gdr_pin_range(accelerator_cuda_gdr_entry_t *entry)
{
    accelerator_cuda_gdr_info_t info;
    void *map;

    if (0 != accelerator_cuda_gdr_fn.pin_buffer(accelerator_cuda_gdr, entry->pin_addr,
                                                entry->pin_len, 0, 0, &entry->mh)) {
        ACCELERATOR_CUDA_GDR_VERBOSE(20, "cannot pin %zu bytes at %p (out of BAR space?)",
                                     entry->pin_len, (void *) entry->pin_addr);
        return false;
    }
    if (0 != accelerator_cuda_gdr_fn.map(accelerator_cuda_gdr, entry->mh, &map, entry->pin_len)) {
        accelerator_cuda_gdr_fn.unpin_buffer(accelerator_cuda_gdr, entry->mh);
        ACCELERATOR_CUDA_GDR_VERBOSE(20, "cannot map %zu bytes at %p", entry->pin_len,
                                     (void *) entry->pin_addr);
        return false;
    }
    if (0 != accelerator_cuda_gdr_fn.get_info(accelerator_cuda_gdr, entry->mh, &info)
        /* The range is page aligned, so the driver maps it from its start */
        || info.va != entry->pin_addr) {
        accelerator_cuda_gdr_fn.unmap(accelerator_cuda_gdr, entry->mh, map, entry->pin_len);
        accelerator_cuda_gdr_fn.unpin_buffer(accelerator_cuda_gdr, entry->mh);
        return false;
    }
    entry->va = info.va;
    entry->mapped_size = info.mapped_size;
    entry->map = map;
    accelerator_cuda_gdr_pinned_bytes += entry->pin_len;
    return true;
}

/* Pin and map the whole allocation holding a device buffer. Returns false when that
 * is not possible, and the allocation then keeps the stream path. */
static bool accelerator_cuda_gdr_pin(accelerator_cuda_gdr_entry_t *entry, uintptr_t start,
                                     size_t size)
{
    bool pinned;

    entry->map = NULL;
    entry->alloc_start = start;
    entry->pin_addr = start & ~(ACCELERATOR_CUDA_GDR_PAGE_SIZE - 1);
    entry->pin_len = accelerator_cuda_gdr_pin_len(start, size);
    if (entry->pin_len > opal_accelerator_cuda_gdrcopy_max_pin) {
        return false;
    }
    pthread_rwlock_wrlock(&accelerator_cuda_gdr_map_lock);
    pinned = accelerator_cuda_gdr_pin_range(entry);
    pthread_rwlock_unlock(&accelerator_cuda_gdr_map_lock);
    return pinned;
}

/* Copy to a mapping and, if the user asked for it, flush the write so that other GPUs and
 * kernels already running see it: gdr_copy_to_mapping orders the CPU stores, but a CPU store
 * through the BAR is a GPUDirect RDMA write, which only work launched afterwards on the owning
 * GPU is sure to see. Returns 0 only when everything asked for was done. */
static int accelerator_cuda_gdr_copy_to_device(accelerator_cuda_gdr_mh_t mh, char *map,
                                               const void *src, size_t size)
{
    int rc = accelerator_cuda_gdr_fn.copy_to_mapping(mh, map, src, size);

#if CUDA_VERSION >= 11030
    if (0 == rc && opal_accelerator_cuda_gdrcopy_flush_writes) {
        CUresult result = cuFlushGPUDirectRDMAWrites(
            CU_FLUSH_GPU_DIRECT_RDMA_WRITES_TARGET_CURRENT_CTX,
            CU_FLUSH_GPU_DIRECT_RDMA_WRITES_TO_ALL_DEVICES);
        if (CUDA_SUCCESS != result) {
            if (0 == opal_atomic_swap_32(&accelerator_cuda_gdr_flush_failed, 1)) {
                opal_show_help("help-accelerator-cuda.txt", "GDRCopy flush failed", true,
                               OPAL_PROC_MY_HOSTNAME, result);
            }
            rc = -1;
        }
    }
#endif
    return rc;
}

/* The least recently used entry no copy is using; one with a mapping only when
 * pinned_only. NULL when there is none. */
static accelerator_cuda_gdr_entry_t *accelerator_cuda_gdr_lru(bool pinned_only)
{
    accelerator_cuda_gdr_entry_t *victim = NULL;

    for (int i = 0; i < accelerator_cuda_gdr_ncached; ++i) {
        accelerator_cuda_gdr_entry_t *entry = &accelerator_cuda_gdr_cache[i];
        if (0 != entry->users || (pinned_only && NULL == entry->map)) {
            continue;
        }
        if (NULL == victim || entry->last_use < victim->last_use) {
            victim = entry;
        }
    }
    return victim;
}

/* A cache entry for a new allocation of needed bytes to pin, called with the lock held.
 * When the cache or the pinned-bytes budget is full, the entries of freed allocations are
 * released first (that costs a cuPointerGetAttributes per entry, so it is not done on every
 * miss), then the least recently used ones. NULL when every entry is in use. */
static accelerator_cuda_gdr_entry_t *accelerator_cuda_gdr_new_entry(size_t needed)
{
    accelerator_cuda_gdr_entry_t *entry;

    if (accelerator_cuda_gdr_ncached >= opal_accelerator_cuda_gdrcopy_cache_size
        || accelerator_cuda_gdr_pinned_bytes + needed > opal_accelerator_cuda_gdrcopy_max_pinned) {
        for (int i = 0; i < accelerator_cuda_gdr_ncached; ++i) {
            entry = &accelerator_cuda_gdr_cache[i];
            if (NULL != entry->map && 0 == entry->users
                && accelerator_cuda_gdr_entry_freed(entry)) {
                accelerator_cuda_gdr_release(entry);
                /* buffer IDs start at 1, so 0 marks a free slot */
                entry->buffer_id = 0;
            }
        }
    }
    while (accelerator_cuda_gdr_pinned_bytes + needed > opal_accelerator_cuda_gdrcopy_max_pinned) {
        entry = accelerator_cuda_gdr_lru(true);
        if (NULL == entry) {
            return NULL;
        }
        accelerator_cuda_gdr_release(entry);
        entry->buffer_id = 0;
    }
    for (int i = 0; i < accelerator_cuda_gdr_ncached; ++i) {
        entry = &accelerator_cuda_gdr_cache[i];
        if (0 == entry->buffer_id && 0 == entry->users) {
            return entry;
        }
    }
    if (accelerator_cuda_gdr_ncached < opal_accelerator_cuda_gdrcopy_cache_size) {
        entry = &accelerator_cuda_gdr_cache[accelerator_cuda_gdr_ncached++];
        entry->users = 0;
        entry->buffer_id = 0;
        entry->map = NULL;
        return entry;
    }
    entry = accelerator_cuda_gdr_lru(false);
    if (NULL != entry) {
        accelerator_cuda_gdr_release(entry);
    }
    return entry;
}

/* Copy between host and device memory with GDRCopy. Returns
 * OPAL_ERR_NOT_AVAILABLE when the copy must take the stream path. */
static int accelerator_cuda_gdr_copy(void *dest, const void *src, size_t size,
                                     opal_accelerator_transfer_type_t type)
{
    CUpointer_attribute attrs[] = {CU_POINTER_ATTRIBUTE_MEMORY_TYPE,
                                   CU_POINTER_ATTRIBUTE_IS_MANAGED,
                                   CU_POINTER_ATTRIBUTE_BUFFER_ID,
                                   CU_POINTER_ATTRIBUTE_RANGE_START_ADDR,
                                   CU_POINTER_ATTRIBUTE_RANGE_SIZE};
    CUmemorytype mem_type = 0;
    unsigned int is_managed = 0;
    unsigned long long buffer_id = 0;
    CUdeviceptr range_start = 0;
    size_t range_size = 0;
    void *values[] = {&mem_type, &is_managed, &buffer_id, &range_start, &range_size};
    accelerator_cuda_gdr_entry_t *entry = NULL;
    uintptr_t dev_ptr;
    bool to_device;
    accelerator_cuda_gdr_mh_t mh;
    char *map;
    int copied = 0;

    if (0 == accelerator_cuda_gdr_state
        || (size > opal_accelerator_cuda_gdrcopy_htod_limit
            && size > opal_accelerator_cuda_gdrcopy_dtoh_limit)) {
        return OPAL_ERR_NOT_AVAILABLE;
    }

    /* Find which side is device memory, unless the caller said */
    if (MCA_ACCELERATOR_TRANSFER_HTOD == type || MCA_ACCELERATOR_TRANSFER_UNSPEC == type) {
        if (CUDA_SUCCESS != cuPointerGetAttributes(5, attrs, values, (CUdeviceptr) dest)) {
            return OPAL_ERR_NOT_AVAILABLE;
        }
    }
    if (CU_MEMORYTYPE_DEVICE == mem_type) {
        to_device = true;
        dev_ptr = (uintptr_t) dest;
    } else {
        if (MCA_ACCELERATOR_TRANSFER_HTOD == type
            || CUDA_SUCCESS != cuPointerGetAttributes(5, attrs, values, (CUdeviceptr) src)
            || CU_MEMORYTYPE_DEVICE != mem_type) {
            return OPAL_ERR_NOT_AVAILABLE;
        }
        to_device = false;
        dev_ptr = (uintptr_t) src;
    }
    /* An allocation too large to pin (the slabs of a pooling allocator, for one) never
     * gets a cache entry, so it neither takes the lock nor evicts a useful entry. */
    if (is_managed || 0 == buffer_id
        || size > (to_device ? opal_accelerator_cuda_gdrcopy_htod_limit
                             : opal_accelerator_cuda_gdrcopy_dtoh_limit)
        || accelerator_cuda_gdr_pin_len((uintptr_t) range_start, range_size)
               > opal_accelerator_cuda_gdrcopy_max_pin) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    /* The flush the user asked for does not work here, so a copy to device memory takes the
     * stream path, which is a CUDA copy and not a GPUDirect RDMA write. */
    if (to_device && 0 != accelerator_cuda_gdr_flush_failed) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    /* A device-to-device copy keeps the stream path. When the source is
     * device memory, the destination was already found not to be. */
    if (MCA_ACCELERATOR_TRANSFER_UNSPEC == type && to_device) {
        /* cuPointerGetAttributes, unlike cuPointerGetAttribute, does not
         * take an error path on host memory */
        CUmemorytype other_type = 0;
        void *other_value[] = {&other_type};
        /* If the query fails the source may be device memory, which the CPU cannot read */
        if (CUDA_SUCCESS != cuPointerGetAttributes(1, attrs, other_value, (CUdeviceptr) src)
            || CU_MEMORYTYPE_DEVICE == other_type) {
            return OPAL_ERR_NOT_AVAILABLE;
        }
    }

    OPAL_THREAD_LOCK(&accelerator_cuda_gdr_lock);
    if (OPAL_UNLIKELY(1 != accelerator_cuda_gdr_state)) {
        if (-1 == accelerator_cuda_gdr_state) {
            accelerator_cuda_gdr_state = (OPAL_SUCCESS == accelerator_cuda_gdr_open()) ? 1 : 0;
        }
        if (1 != accelerator_cuda_gdr_state) {
            OPAL_THREAD_UNLOCK(&accelerator_cuda_gdr_lock);
            return OPAL_ERR_NOT_AVAILABLE;
        }
    }
#if CUDA_VERSION < 11030
    if (to_device && 0 != accelerator_cuda_gdr_flush_failed) {
        /* found out by the open above */
        OPAL_THREAD_UNLOCK(&accelerator_cuda_gdr_lock);
        return OPAL_ERR_NOT_AVAILABLE;
    }
#endif
    ++accelerator_cuda_gdr_clock;
    for (int i = 0; i < accelerator_cuda_gdr_ncached; ++i) {
        if (accelerator_cuda_gdr_cache[i].buffer_id == buffer_id) {
            entry = &accelerator_cuda_gdr_cache[i];
            break;
        }
    }
    if (NULL != entry) {
        entry->last_use = accelerator_cuda_gdr_clock;
        if (accelerator_cuda_gdr_miss_score > 0) {
            --accelerator_cuda_gdr_miss_score;
        }
    } else if (accelerator_cuda_gdr_clock >= accelerator_cuda_gdr_backoff_until) {
        accelerator_cuda_gdr_miss_score += ACCELERATOR_CUDA_GDR_MISS_COST;
        if (accelerator_cuda_gdr_miss_score > ACCELERATOR_CUDA_GDR_MISS_LIMIT) {
            accelerator_cuda_gdr_miss_score = 0;
            accelerator_cuda_gdr_backoff_until = accelerator_cuda_gdr_clock
                                                 + ACCELERATOR_CUDA_GDR_BACKOFF_COPIES;
            ACCELERATOR_CUDA_GDR_VERBOSE(10, "working set exceeds the %d cached allocations, "
                                         "not pinning new ones for %d copies",
                                         opal_accelerator_cuda_gdrcopy_cache_size,
                                         ACCELERATOR_CUDA_GDR_BACKOFF_COPIES);
        }
        entry = accelerator_cuda_gdr_new_entry(
            accelerator_cuda_gdr_pin_len((uintptr_t) range_start, range_size));
        if (NULL != entry) {
            entry->buffer_id = buffer_id;
            entry->last_use = accelerator_cuda_gdr_clock;
            if (!accelerator_cuda_gdr_pin(entry, (uintptr_t) range_start, range_size)) {
                /* not remembered: BAR space may come back, and the back-off bounds the retries */
                entry->buffer_id = 0;
                entry = NULL;
            }
        }
    }
    if (NULL == entry || NULL == entry->map || dev_ptr < entry->va
        || dev_ptr + size > entry->va + entry->mapped_size) {
        OPAL_THREAD_UNLOCK(&accelerator_cuda_gdr_lock);
        return OPAL_ERR_NOT_AVAILABLE;
    }
    /* The copy runs outside the lock; an entry in use is never evicted. */
    opal_atomic_add_fetch_32(&entry->users, 1);
    mh = entry->mh;
    map = entry->map + (dev_ptr - entry->va);
    OPAL_THREAD_UNLOCK(&accelerator_cuda_gdr_lock);

    if (opal_accelerator_cuda_gdrcopy_sync_default_stream) {
        /* Anything but success (not just a busy stream) means the ordering of the stream
         * path cannot be given, and the stream path then reports the error itself. */
        CUresult result = cuStreamQuery(CU_STREAM_LEGACY);
        if (CUDA_ERROR_NOT_READY == result) {
            result = cuStreamSynchronize(CU_STREAM_LEGACY);
        }
        if (CUDA_SUCCESS != result) {
            copied = -1;
        }
    }
    if (0 == copied) {
        pthread_rwlock_rdlock(&accelerator_cuda_gdr_map_lock);
        if (to_device) {
            copied = accelerator_cuda_gdr_copy_to_device(mh, map, src, size);
        } else {
            copied = accelerator_cuda_gdr_fn.copy_from_mapping(mh, dest, map, size);
        }
        pthread_rwlock_unlock(&accelerator_cuda_gdr_map_lock);
    }
    opal_atomic_add_fetch_32(&entry->users, -1);
    /* on failure the caller copies on the stream */
    return (0 == copied) ? OPAL_SUCCESS : OPAL_ERR_NOT_AVAILABLE;
}

void opal_accelerator_cuda_gdrcopy_finalize(void)
{
    if (1 == accelerator_cuda_gdr_state) {
        for (int i = 0; i < accelerator_cuda_gdr_ncached; ++i) {
            accelerator_cuda_gdr_release(&accelerator_cuda_gdr_cache[i]);
        }
        accelerator_cuda_gdr_fn.close(accelerator_cuda_gdr);
        opal_dl_close(accelerator_cuda_gdr_dl);
    }
    accelerator_cuda_gdr_ncached = 0;
    accelerator_cuda_gdr_pinned_bytes = 0;
    accelerator_cuda_gdr_clock = 0;
    accelerator_cuda_gdr_backoff_until = 0;
    accelerator_cuda_gdr_miss_score = 0;
    accelerator_cuda_gdr_flush_failed = 0;
    accelerator_cuda_gdr_state = -1;
}

static int accelerator_cuda_memcpy(int dest_dev_id, int src_dev_id, void *dest, const void *src,
                            size_t size, opal_accelerator_transfer_type_t type)
{
    CUresult result;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if (NULL == dest || NULL == src || size < 0) {
        return OPAL_ERR_BAD_PARAM;
    }
    if (0 == size) {
        return OPAL_SUCCESS;
    }

    if (opal_accelerator_cuda_gdrcopy && MCA_ACCELERATOR_TRANSFER_DTOD != type
        && MCA_ACCELERATOR_TRANSFER_HTOH != type
        && OPAL_SUCCESS == accelerator_cuda_gdr_copy(dest, src, size, type)) {
        return OPAL_SUCCESS;
    }

    /* Async copy then synchronize is the default behavior as some applications
     * cannot utilize synchronous copies. In addition, host memory does not need
     * to be page-locked if an Async memory copy is done (It just makes it synchronous
     * which is what we want anyway):
     * https://docs.nvidia.com/cuda/cuda-c-programming-guide/index.html#concurrent-execution-host-device
     * Additionally, cuMemcpy is not necessarily always synchronous. See:
     * https://docs.nvidia.com/cuda/cuda-driver-api/api-sync-behavior.html
     * TODO: Add optimizations for type field */
    result = cuMemcpyAsync((CUdeviceptr) dest, (CUdeviceptr) src, size,
                           *(CUstream *) opal_accelerator_cuda_memcpy_stream.base.stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemcpyAsync failed", true, dest, src,
                       size, result);
        return OPAL_ERROR;
    }
    result = cuStreamSynchronize(*(CUstream *) opal_accelerator_cuda_memcpy_stream.base.stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuStreamSynchronize failed", true,
                       OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}

static int accelerator_cuda_memmove_async(int dest_dev_id, int src_dev_id, void *dest,
                                          const void *src, size_t size,
                                          opal_accelerator_stream_t *stream,
                                          opal_accelerator_transfer_type_t type)
{
    CUdeviceptr tmp;
    CUresult result;
    void *ptr;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if (NULL == dest || NULL == src || size <= 0) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = accelerator_cuda_mem_alloc_stream(src_dev_id, &ptr, size, stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        return OPAL_ERROR;
    }
    tmp = (CUdeviceptr)ptr;
    result = cuMemcpyAsync(tmp, (CUdeviceptr) src, size, *(CUstream*)stream->stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemcpyAsync failed", true, tmp, src, size,
                       result);
        return OPAL_ERROR;
    }
    result = cuMemcpyAsync((CUdeviceptr) dest, tmp, size, *(CUstream*)stream->stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemcpyAsync failed", true, dest, tmp,
                       size, result);
        return OPAL_ERROR;
    }
    return accelerator_cuda_mem_release_stream(src_dev_id, ptr, stream);
}

static int accelerator_cuda_memmove(int dest_dev_id, int src_dev_id, void *dest, const void *src, size_t size,
                                    opal_accelerator_transfer_type_t type)
{
    int ret;

    ret = accelerator_cuda_memmove_async(dest_dev_id, src_dev_id, dest, src, size, &opal_accelerator_cuda_memcpy_stream.base, type);
    if (OPAL_SUCCESS != ret) {
        return OPAL_ERROR;
    }
    ret = accelerator_cuda_sync_stream(&opal_accelerator_cuda_memcpy_stream.base);
    if (OPAL_UNLIKELY(OPAL_SUCCESS != ret)) {
        opal_show_help("help-accelerator-cuda.txt", "cuStreamSynchronize failed", true,
                       OPAL_PROC_MY_HOSTNAME, ret);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}

static int accelerator_cuda_mem_alloc(int dev_id, void **ptr, size_t size)
{
    CUresult result;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if (NULL == ptr || 0 == size) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuMemAlloc((CUdeviceptr *) ptr, size);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemAlloc failed", true,
                        OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}



static int accelerator_cuda_mem_alloc_stream(int dev_id, void **addr, size_t size,
                                             opal_accelerator_stream_t *stream)
{

    int delayed_init = opal_accelerator_cuda_delayed_init();
    if (OPAL_UNLIKELY(0 != delayed_init)) {
        return delayed_init;
    }

    /* fall-back to regular stream allocation */

    CUresult result = cuMemAllocAsync((CUdeviceptr*)addr, size, *(CUstream*)stream->stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemAlloc failed", true,
                        OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}

static int accelerator_cuda_mem_release(int dev_id, void *ptr)
{
    CUresult result;
    if (NULL != ptr) {
        result = cuMemFree((CUdeviceptr) ptr);
        if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
            opal_show_help("help-accelerator-cuda.txt", "cuMemFree failed", true,
                           OPAL_PROC_MY_HOSTNAME, result);
            return OPAL_ERROR;
        }
    }
    return 0;
}

static int accelerator_cuda_mem_release_stream(int dev_id, void *addr,
                                               opal_accelerator_stream_t *stream)
{
    CUresult result;

    if (NULL == stream || NULL == addr) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuMemFreeAsync((CUdeviceptr)addr, *(CUstream*)stream->stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemFree failed", true,
                        OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}


static int accelerator_cuda_sync_stream(opal_accelerator_stream_t *stream)
{
    CUresult result;
    result = cuStreamSynchronize(*(CUstream*)stream->stream);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuStreamSynchronize failed", true,
                       OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}


static int accelerator_cuda_get_address_range(int dev_id, const void *ptr, void **base,
                                       size_t *size)
{
    CUresult result;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if (NULL == ptr || NULL == base || NULL == size) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuMemGetAddressRange((CUdeviceptr *) base, size, (CUdeviceptr) ptr);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemGetAddressRange failed 2", true,
                       OPAL_PROC_MY_HOSTNAME, result, ptr);
        return OPAL_ERROR;
    } else {
        opal_output_verbose(50, opal_accelerator_base_framework.framework_output,
                            "CUDA: cuMemGetAddressRange passed: addr=%p, pbase=%p, psize=%lu ",
                            ptr, *(char **) base, *size);
    }
    return 0;
}

static bool accelerator_cuda_is_ipc_enabled(void)
{
    return true;
}

static void mca_accelerator_cuda_ipc_handle_destruct(opal_accelerator_cuda_ipc_handle_t *handle)
{
    if (NULL != handle && NULL != handle->base.dev_ptr) {
        cuIpcCloseMemHandle((CUdeviceptr) handle->base.dev_ptr);
        handle->base.dev_ptr = NULL;
    }
}

OBJ_CLASS_INSTANCE(
    opal_accelerator_cuda_ipc_handle_t,
    opal_accelerator_ipc_handle_t,
    NULL,
    mca_accelerator_cuda_ipc_handle_destruct);

static int accelerator_cuda_get_ipc_handle(int dev_id, void *dev_ptr,
                                           opal_accelerator_ipc_handle_t *handle)
{
    if (NULL == dev_ptr || NULL == handle) {
        return OPAL_ERR_BAD_PARAM;
    }

    CUipcMemHandle cuda_ipc_handle;
    opal_accelerator_cuda_ipc_handle_t *cuda_handle = (opal_accelerator_cuda_ipc_handle_t *) handle;

    OBJ_CONSTRUCT(cuda_handle, opal_accelerator_cuda_ipc_handle_t);
    cuda_handle->base.dev_ptr = NULL;

    CUresult err = cuIpcGetMemHandle(&cuda_ipc_handle,
				     (CUdeviceptr)dev_ptr);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != err)) {
        opal_output_verbose(10, opal_accelerator_base_framework.framework_output,
                            "Error in cuIpcGetMemHandle dev_ptr %p", dev_ptr);
        OBJ_DESTRUCT(cuda_handle);
        return OPAL_ERROR;
    }
    memcpy(cuda_handle->base.handle, &cuda_ipc_handle, IPC_MAX_HANDLE_SIZE);

    return OPAL_SUCCESS;
}

static int accelerator_cuda_import_ipc_handle(int dev_id, uint8_t ipc_handle[IPC_MAX_HANDLE_SIZE],
                                              opal_accelerator_ipc_handle_t *handle)
{
    opal_accelerator_cuda_ipc_handle_t *cuda_handle = (opal_accelerator_cuda_ipc_handle_t *) handle;
    OBJ_CONSTRUCT(cuda_handle, opal_accelerator_cuda_ipc_handle_t);
    memcpy(cuda_handle->base.handle, ipc_handle, IPC_MAX_HANDLE_SIZE);

    return OPAL_SUCCESS;
}

static int accelerator_cuda_open_ipc_handle(int dev_id, opal_accelerator_ipc_handle_t *handle,
                                            void **dev_ptr)
{
    if (NULL == dev_ptr || NULL == handle) {
        return OPAL_ERR_BAD_PARAM;
    }

    CUresult err = cuIpcOpenMemHandle((CUdeviceptr *) &handle->dev_ptr,
				      *(CUipcMemHandle*)handle->handle,
				      CU_IPC_MEM_LAZY_ENABLE_PEER_ACCESS);
    if (CUDA_ERROR_ALREADY_MAPPED == err) {
        return OPAL_ERR_WOULD_BLOCK;
    }
    else if (CUDA_SUCCESS != err) {
        opal_output_verbose(10, opal_accelerator_base_framework.framework_output,
                            "error in cuIpcOpenMemHandle");
        return OPAL_ERROR;
    }
    *dev_ptr = handle->dev_ptr;

    return OPAL_SUCCESS;
}

static int accelerator_cuda_compare_ipc_handles(uint8_t handle_1[IPC_MAX_HANDLE_SIZE],
                                                uint8_t handle_2[IPC_MAX_HANDLE_SIZE])
{
    return memcmp(handle_1, handle_2, IPC_MAX_HANDLE_SIZE);
}

static void mca_accelerator_cuda_ipc_event_handle_destruct(opal_accelerator_cuda_ipc_handle_t *handle)
{
    // Just a place holder, there is no cuIpcCloseEventHandle.
}

OBJ_CLASS_INSTANCE(
    opal_accelerator_cuda_ipc_event_handle_t,
    opal_accelerator_ipc_event_handle_t,
    NULL,
    mca_accelerator_cuda_ipc_event_handle_destruct);

static int accelerator_cuda_get_ipc_event_handle(opal_accelerator_event_t *event,
                                                 opal_accelerator_ipc_event_handle_t *handle)
{
    if (NULL == event || NULL == handle) {
        return OPAL_ERR_BAD_PARAM;
    }

    CUipcEventHandle cuda_ipc_handle;
    opal_accelerator_cuda_ipc_event_handle_t *cuda_handle = (opal_accelerator_cuda_ipc_event_handle_t *) handle;
    OBJ_CONSTRUCT(cuda_handle, opal_accelerator_cuda_ipc_event_handle_t);

    memset(cuda_ipc_handle.reserved, 0, CU_IPC_HANDLE_SIZE);
    CUresult err = cuIpcGetEventHandle(&cuda_ipc_handle,
                                          *((CUevent *)event->event));
    if (OPAL_UNLIKELY(CUDA_SUCCESS != err)) {
        opal_output_verbose(10, opal_accelerator_base_framework.framework_output,
                            "error in cuIpcGetEventHandle");
        OBJ_DESTRUCT(cuda_handle);
        return OPAL_ERROR;
    }
    memcpy(cuda_handle->base.handle, &cuda_ipc_handle, IPC_MAX_HANDLE_SIZE);

    return OPAL_SUCCESS;
}

static int accelerator_cuda_import_ipc_event_handle(uint8_t ipc_handle[IPC_MAX_HANDLE_SIZE],
                                                    opal_accelerator_ipc_event_handle_t *handle)
{
    opal_accelerator_cuda_ipc_handle_t *cuda_handle = (opal_accelerator_cuda_ipc_handle_t *) handle;

    OBJ_CONSTRUCT(cuda_handle, opal_accelerator_cuda_ipc_handle_t);
    memcpy(cuda_handle->base.handle, ipc_handle, IPC_MAX_HANDLE_SIZE);

    return OPAL_SUCCESS;
}

static int accelerator_cuda_open_ipc_event_handle(opal_accelerator_ipc_event_handle_t *handle,
                                                  opal_accelerator_event_t *event)
{
    if (NULL == event || NULL == handle) {
        return OPAL_ERR_BAD_PARAM;
    }

    opal_accelerator_cuda_ipc_event_handle_t *cuda_handle = (opal_accelerator_cuda_ipc_event_handle_t *) handle;
    opal_accelerator_cuda_event_t *cuda_event = (opal_accelerator_cuda_event_t *) event;
    OBJ_CONSTRUCT(cuda_event, opal_accelerator_cuda_event_t);
    cuda_event->base.event = malloc(sizeof(CUevent));
    if (NULL == cuda_event->base.event) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    CUresult err = cuIpcOpenEventHandle( (CUevent *)cuda_event->base.event,
					 *((CUipcEventHandle*)cuda_handle->base.handle));
    if (OPAL_UNLIKELY(CUDA_SUCCESS != err)) {
        opal_output_verbose(10, opal_accelerator_base_framework.framework_output,
                            "error in cuIpcOpenEventHandle");
        return OPAL_ERROR;
    }

    return OPAL_SUCCESS;
}

static int accelerator_cuda_host_register(int dev_id, void *ptr, size_t size)
{
    CUresult result;
    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if (NULL == ptr && size > 0) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuMemHostRegister(ptr, size, 0);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuMemHostRegister failed", true,
                       ptr, size, OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }

    return OPAL_SUCCESS;
}

static int accelerator_cuda_host_unregister(int dev_id, void *ptr)
{
    CUresult result;
    if (NULL != ptr) {
        result = cuMemHostUnregister(ptr);
        if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
            opal_show_help("help-accelerator-cuda.txt", "cuMemHostUnregister failed", true,
                           ptr, OPAL_PROC_MY_HOSTNAME, result);
            return OPAL_ERROR;
        }
    }
    return OPAL_SUCCESS;
}

static int accelerator_cuda_get_device(int *dev_id)
{
    CUdevice cuDev;
    CUresult result;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if (NULL == dev_id) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuCtxGetDevice(&cuDev);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuCtxGetDevice failed", true,
                       result);
        return OPAL_ERROR;
    }
    *dev_id = cuDev;
    return 0;
}

static int accelerator_cuda_get_device_pci_attr(int dev_id, opal_accelerator_pci_attr_t *pci_attr)
{
    CUresult result;
    int ret;
    static const int PCI_BUS_ID_LENGTH = 13;
    char pci_bus_id[PCI_BUS_ID_LENGTH];
    char domain_id[5] = {0}, bus_id[3] = {0}, device_id[3] = {0}, function_id[2] = {0};

    if (NULL == pci_attr) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuDeviceGetPCIBusId(pci_bus_id, PCI_BUS_ID_LENGTH, dev_id);

    if (CUDA_SUCCESS != result) {
        opal_output_verbose(5, opal_accelerator_base_framework.framework_output,
                            "CUDA: Failed to get device PCI bus id");
        return OPAL_ERROR;
    }

    ret = sscanf(pci_bus_id, "%4s:%2s:%2s.%1s", domain_id, bus_id, device_id, function_id);
    if (4 > ret) {
        opal_output_verbose(5, opal_accelerator_base_framework.framework_output,
                            "CUDA: Failed to parse device PCI bus id");
        return OPAL_ERROR;
    }

    errno = 0;
    pci_attr->domain_id = strtol(domain_id, NULL, 16);
    pci_attr->bus_id = strtol(bus_id, NULL, 16);
    pci_attr->device_id = strtol(device_id, NULL, 16);
    pci_attr->function_id = strtol(function_id, NULL, 16);
    if (0 != errno) {
        return OPAL_ERROR;
    }

    return OPAL_SUCCESS;
}

static int accelerator_cuda_device_can_access_peer(int *access, int dev1, int dev2)
{
    CUresult result;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    if (NULL == access) {
        return OPAL_ERR_BAD_PARAM;
    }

    result = cuDeviceCanAccessPeer(access, (CUdevice) dev1, (CUdevice) dev2);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuDeviceCanAccessPeer failed", true,
                       OPAL_PROC_MY_HOSTNAME, result);
        return OPAL_ERROR;
    }
    return 0;
}

/*
 * Get the buffer ID from the memory.
 * This is needed to ensure the cached registration is not stale.  If
 * we fail to get buffer ID, print an error and set buffer ID to 0.
 * Also set SYNC_MEMOPS on any GPU registration to ensure that
 * synchronous copies complete before the buffer is accessed.
 */
static int accelerator_cuda_get_buffer_id(int dev_id, const void *addr, opal_accelerator_buffer_id_t *buf_id)
{
    CUresult result;
    int enable = 1;

    int delayed_init = opal_accelerator_cuda_delayed_init_check();
    if (OPAL_UNLIKELY(OPAL_SUCCESS != delayed_init)) {
        return delayed_init;
    }

    result = cuPointerGetAttribute((unsigned long long *)buf_id, CU_POINTER_ATTRIBUTE_BUFFER_ID, (CUdeviceptr) addr);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "bufferID failed", true, OPAL_PROC_MY_HOSTNAME,
                       result);
        return OPAL_ERROR;
    }
    result = cuPointerSetAttribute(&enable, CU_POINTER_ATTRIBUTE_SYNC_MEMOPS,
                                       (CUdeviceptr) addr);
    if (OPAL_UNLIKELY(CUDA_SUCCESS != result)) {
        opal_show_help("help-accelerator-cuda.txt", "cuPointerSetAttribute failed", true,
                       OPAL_PROC_MY_HOSTNAME, result, addr);
        return OPAL_ERROR;
    }
    return OPAL_SUCCESS;
}



static int accelerator_cuda_get_num_devices(int *num_devices)
{

    int delayed_init = opal_accelerator_cuda_delayed_init();
    if (OPAL_UNLIKELY(0 != delayed_init)) {
        return delayed_init;
    }

    *num_devices = opal_accelerator_cuda_num_devices;
    return OPAL_SUCCESS;
}

static int accelerator_cuda_get_mem_bw(int device, float *bw)
{
    int delayed_init = opal_accelerator_cuda_delayed_init();
    if (OPAL_UNLIKELY(0 != delayed_init)) {
        return delayed_init;
    }
    assert(opal_accelerator_cuda_mem_bw != NULL);

    *bw = opal_accelerator_cuda_mem_bw[device];
    return OPAL_SUCCESS;
}

static void accelerator_cuda_get_memkind (ompi_memkind_t *memkind)
{
  memkind->im_name = strdup("cuda");
  memkind->im_no_restrictors = false;
  memkind->im_num_restrictors = 3;
  memkind->im_restrictors[0] = strdup("host");
  memkind->im_restrictors[1] = strdup("device");
  memkind->im_restrictors[2] = strdup("managed");

  return;
}
