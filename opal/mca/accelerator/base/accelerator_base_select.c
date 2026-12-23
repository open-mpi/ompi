/*
 * Copyright (c) 2004-2010 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2007 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2012-2015 Los Alamos National Security, LLC.  All rights
 *                         reserved.
 * Copyright (c) 2013-2020 Intel, Inc.  All rights reserved.
 * Copyright (c) 2015-2020 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2020-2022 Amazon.com, Inc. or its affiliates.  All Rights
 * Copyright (c) 2018-2020 Triad National Security, LLC. All rights
 * Copyright (c) 2022      IBM Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"

#include <string.h>

#include "opal/mca/accelerator/accelerator.h"
#include "opal/mca/accelerator/base/base.h"
#include "opal/class/opal_list.h"
#include "opal/constants.h"
#include "opal/mca/base/base.h"
#include "opal/mca/base/mca_base_ini.h"
#include "opal/mca/mca.h"
#include "opal/util/output.h"
#include "opal/util/show_help.h"
#include "opal/util/proc.h"

typedef struct accelerator_list_item_t {
  opal_list_item_t super;
  opal_accelerator_base_component_t *accelerator_component;
  opal_accelerator_base_module_t *accelerator_module;
} accelerator_list_item_t;

static void multiple_accelerators_found_help_message(opal_list_t *components);
static void accelerator_publish_ini_keys(void);

int opal_accelerator_base_select(void)
{
    mca_base_component_list_item_t *cli = NULL;
    mca_base_component_t *skip = NULL;
    opal_accelerator_base_component_t *component = NULL;
    opal_accelerator_base_module_t *module = NULL;
    accelerator_list_item_t *ali = NULL, *ali2 = NULL;
    opal_list_t ordered_list, initialized_list;
    opal_list_item_t *item = NULL;

    OBJ_CONSTRUCT(&ordered_list, opal_list_t);
    OBJ_CONSTRUCT(&initialized_list, opal_list_t);

    /* Traverse the list of available components and create a new ordered list with
       the NULL Component on the back of the new list */
    OPAL_LIST_FOREACH(cli, &opal_accelerator_base_framework.framework_components, mca_base_component_list_item_t) {
        ali = (accelerator_list_item_t*) malloc(sizeof(accelerator_list_item_t));
        if (NULL == ali) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }

        OBJ_CONSTRUCT(ali, opal_list_item_t);
        ali->accelerator_component = (opal_accelerator_base_component_t *) cli->cli_component;

        if (0 == strcmp(cli->cli_component->mca_component_name, "null")) {
            opal_list_append(&ordered_list, (opal_list_item_t*) ali);
        }
        else {
            opal_list_prepend(&ordered_list, (opal_list_item_t*) ali);
        }
    }

    /* Traverse the ordered list of available components and try and initialize every component.
     * Save all initialized components in initialized component list. */
    OPAL_LIST_FOREACH(ali, &ordered_list, accelerator_list_item_t) {
        component = ali->accelerator_component;
        if (NULL == component->accelerator_init) {
            opal_output_verbose(10, opal_accelerator_base_framework.framework_output,
                                 "select: no init function; ignoring component %s",
                                 component->base_version.mca_component_name);
            continue;
        }

        opal_output_verbose(10, opal_accelerator_base_framework.framework_output,
                            "select: initializing %s component %s",
                            component->base_version.mca_type_name,
                            component->base_version.mca_component_name);

        module = component->accelerator_init();

        if (NULL != module) {
            ali2 = (accelerator_list_item_t*) malloc(sizeof(accelerator_list_item_t));
            if (NULL == ali2) {
                return OPAL_ERR_OUT_OF_RESOURCE;
            }

            OBJ_CONSTRUCT(ali2, opal_list_item_t);

            ali2->accelerator_component = ali->accelerator_component;
            ali2->accelerator_module = module;

            opal_list_append(&initialized_list, (opal_list_item_t*) ali2);
        }
    }

    /* There are four possible cases to handle:
     * 1. List empty, someone selected a component with --mca accelerator <component> and it fails to initialize
     * 2. There is 1 component in the list (NULL will always initialize, or someone selected a component)
     * 3. There are 2 components in the list (User Defined, and NULL)
     * 4. There are 3+ components in the list (User Defined1, User Defined 2, ..., NULL)
     *
     * Case 1: Abort and show simple help message
     * Case 2 & 3 can be handled the same way by selecting the first component in the list
     * Case 4: Show help (with a string containing all initialized components) and abort
    */
    if (0 == initialized_list.opal_list_length) {
        opal_show_help("help-accelerator-base.txt", "No Accelerators Found", true);
        /* leaks memory, but doesn't matter b/c ompi is aborting */
        return OPAL_ERR_FATAL;
    } else if (2 >= initialized_list.opal_list_length) {
        ali = (accelerator_list_item_t *) opal_list_get_first(&initialized_list);
        opal_accelerator_base_selected_component = *ali->accelerator_component;
        skip = (mca_base_component_t *) ali->accelerator_component;
        opal_accelerator = *ali->accelerator_module;
    } else {
        multiple_accelerators_found_help_message(&initialized_list);
        /* leaks memory, but doesn't matter b/c ompi is aborting */
        return OPAL_ERR_FATAL;
    }

    opal_output_verbose(10, opal_accelerator_base_framework.framework_output, "selected %s\n",
                        opal_accelerator_base_selected_component.base_version.mca_component_name);

    /* This base function closes, unloads, and removes from the available list all
     * unselected components. The available list will contain only the selected component. */
    mca_base_framework_components_close(&opal_accelerator_base_framework, skip);

    /* Cleanup Lists */
    for (item = opal_list_remove_first(&ordered_list); NULL != item; item = opal_list_remove_first(&ordered_list)) {
        OBJ_DESTRUCT(item);
        free(item);
    }

    for (item = opal_list_remove_first(&initialized_list); NULL != item; item = opal_list_remove_first(&initialized_list)) {
        OBJ_DESTRUCT(item);
        free(item);
    }

    OBJ_DESTRUCT(&ordered_list);
    OBJ_DESTRUCT(&initialized_list);

    accelerator_publish_ini_keys();

    return OPAL_SUCCESS;
}

/*
 * Tell the conditional MCA parameter files (INI format) what was
 * selected, so that sections such as "[accelerator == cuda]" or
 * "[accelerator_model == h100]" can be evaluated.  The parameters
 * that were registered before this point (the ones of the
 * accelerator components, for instance) have read their value
 * already.
 */
/* PCI vendor of the devices that a component drives (0: unknown) */
static unsigned int accelerator_component_vendor(const char *name)
{
    if (0 == strcmp(name, "cuda")) {
        return 0x10de;
    }
    if (0 == strcmp(name, "rocm")) {
        return 0x1002;
    }
    if (0 == strcmp(name, "ze")) {
        return 0x8086;
    }
    return 0;
}

static void accelerator_publish_ini_keys(void)
{
    const char *name = opal_accelerator_base_selected_component.base_version.mca_component_name;
    int num_devices = 0;
    unsigned int vendor_id = 0, device_id = 0;
    bool have_ids = false;
    const char *model = NULL;

    /* Nobody refers to these keys: do not query the devices */
    if (!mca_base_ini_key_wanted("accelerator")) {
        return;
    }

    (void) mca_base_ini_key_register_string("accelerator", name);

    if (NULL != opal_accelerator.num_devices) {
        if (OPAL_SUCCESS != opal_accelerator.num_devices(&num_devices) || num_devices < 0) {
            num_devices = 0;
        }
    }

    /* The accelerator interface does not give the model: find it
       from the PCI identifiers of the first device */
    if (num_devices > 0 && NULL != opal_accelerator.get_device_pci_attr) {
        opal_accelerator_pci_attr_t attr;

        if (OPAL_SUCCESS == opal_accelerator.get_device_pci_attr(0, &attr)
            && OPAL_SUCCESS
                   == mca_base_ini_pci_ids(attr.domain_id, attr.bus_id, attr.device_id,
                                           attr.function_id, &vendor_id, &device_id)) {
            have_ids = true;
        }
    }

    /* Some components (cuda) only know their devices once the
       application has initialized the runtime library, which has not
       happened yet in most processes.  Then, look at the hardware of
       the vendor of the component. */
    if (0 != strcmp(name, "null") && !have_ids) {
        unsigned int component_vendor = accelerator_component_vendor(name);
        unsigned int first_device_id = 0;
        int count = 0;

        if (0 != component_vendor
            && OPAL_SUCCESS
                   == mca_base_ini_pci_accelerators(component_vendor, &count, &first_device_id)) {
            vendor_id = component_vendor;
            device_id = first_device_id;
            have_ids = true;
        }
    }

    if (have_ids) {
        (void) mca_base_ini_key_register_number("accelerator_pci_vendor", vendor_id);
        (void) mca_base_ini_key_register_number("accelerator_pci_device", device_id);
        model = mca_base_ini_accelerator_model(vendor_id, device_id);
    } else {
        /* The identifiers are not known (no accelerator, or no sysfs):
           register the keys without a value, so that the conditions that
           use them are false instead of waiting for a value that will
           never come */
        (void) mca_base_ini_key_register_unavailable("accelerator_pci_vendor",
                                                     MCA_BASE_INI_KEY_NUMBER);
        (void) mca_base_ini_key_register_unavailable("accelerator_pci_device",
                                                     MCA_BASE_INI_KEY_NUMBER);
    }
    (void) mca_base_ini_key_register_string("accelerator_model", model);

    mca_base_ini_keys_publish();
}

static void multiple_accelerators_found_help_message(opal_list_t *components)
{
    accelerator_list_item_t *ali = NULL;
    int i = 0;
    int list_length = components->opal_list_length;
    /* NULL Terminator + Do not include NULL component in list */
    char* component_names = (char*) malloc(1 + ((list_length - 1) * MCA_BASE_MAX_COMPONENT_NAME_LEN));
    component_names[0] = '\0';

    OPAL_LIST_FOREACH(ali, components, accelerator_list_item_t) {
        strcat(component_names, ali->accelerator_component->base_version.mca_component_name);
        /* Do not include NULL component in list */
        if (++i == list_length - 1) {
            break;
        }
        strcat(component_names, ", ");
    }

    opal_show_help("help-accelerator-base.txt", "Multiple Accelerators Found", true, component_names);
    free(component_names);
}
