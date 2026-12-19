/*
 * Copyright (c) 2026      Dezhen Lu.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"

#include <stdlib.h>
#include <string.h>

#include "opal/class/opal_bitmap.h"
#include "opal/constants.h"
#include "opal/mca/threads/mutex.h"
#include "opal/mca/threads/tsd.h"

opal_tsd_key_t opal_tsd_tracked_native_key;

/* protects the ids, the per-key lists and the writes to the slots of a thread */
static opal_mutex_t tracked_lock = OPAL_MUTEX_STATIC_INIT;
static opal_bitmap_t tracked_ids;
static int tracked_count = 0;
static bool tracked_native_key_created = false;
/* the slot tables of all threads */
static opal_tsd_tracked_slots_t *tracked_slots = NULL;

/* take a table off the list, false if it has been freed already */
static bool tracked_slots_remove(opal_tsd_tracked_slots_t *slots)
{
    for (opal_tsd_tracked_slots_t **p = &tracked_slots; NULL != *p; p = &(*p)->next) {
        if (*p == slots) {
            *p = slots->next;
            return true;
        }
    }

    return false;
}

/* destructor of the native key, called on thread exit */
static void _tracked_destructor(void *arg)
{
    opal_tsd_tracked_slots_t *slots = (opal_tsd_tracked_slots_t *) arg;

    /* From here on the table belongs to this thread. If it is not on the list,
     * finalize freed it while the thread was exiting. */
    opal_mutex_lock(&tracked_lock);
    bool found = tracked_slots_remove(slots);
    opal_mutex_unlock(&tracked_lock);
    if (!found) {
        return;
    }

    for (unsigned int i = 0; i < slots->size; ++i) {
        void (*destructor)(void *) = NULL;

        opal_mutex_lock(&tracked_lock);
        opal_tsd_list_item_t *tsd = slots->items[i];
        if (NULL != tsd) {
            slots->items[i] = NULL;
            opal_list_remove_item(&tsd->tracked_key->tsd_list, &tsd->super);
            destructor = tsd->tracked_key->user_destructor;
        }
        opal_mutex_unlock(&tracked_lock);

        if (NULL != tsd) {
            if (NULL != destructor) {
                destructor(tsd->data);
            }
            OBJ_RELEASE(tsd);
        }
    }

    free(slots->items);
    free(slots);
}

/* Called by opal_finalize_util() after its cleanups have released the keys.
 * The native key is kept until then, so that while keys come and go a table is
 * only freed by the thread it belongs to. Freeing it with the last key would
 * race with that thread exiting, and the address of the table could be reused
 * for the table of another thread. */
void opal_tsd_tracked_key_finalize(void)
{
    opal_mutex_lock(&tracked_lock);
    if (0 == tracked_count && tracked_native_key_created) {
        /* no destructor runs for a deleted key, so free the tables here */
        opal_tsd_key_delete(opal_tsd_tracked_native_key);
        tracked_native_key_created = false;
        while (NULL != tracked_slots) {
            opal_tsd_tracked_slots_t *slots = tracked_slots;
            tracked_slots = slots->next;
            free(slots->items);
            free(slots);
        }
    }
    opal_mutex_unlock(&tracked_lock);
}

void opal_tsd_tracked_key_constructor(opal_tsd_tracked_key_t *key)
{
    int id;

    key->id = UINT_MAX;
    key->user_destructor = NULL;
    OBJ_CONSTRUCT(&key->tsd_list, opal_list_t);

    opal_mutex_lock(&tracked_lock);
    if (!tracked_native_key_created) {
        if (OPAL_SUCCESS
            != opal_tsd_key_create(&opal_tsd_tracked_native_key, _tracked_destructor)) {
            opal_mutex_unlock(&tracked_lock);
            return;
        }
        tracked_native_key_created = true;
    }
    if (0 == tracked_count) {
        OBJ_CONSTRUCT(&tracked_ids, opal_bitmap_t);
        opal_bitmap_init(&tracked_ids, 64);
    }
    if (OPAL_SUCCESS == opal_bitmap_find_and_set_first_unset_bit(&tracked_ids, &id)) {
        key->id = (unsigned int) id;
        ++tracked_count;
    }
    opal_mutex_unlock(&tracked_lock);
}

void opal_tsd_tracked_key_destructor(opal_tsd_tracked_key_t *key)
{
    opal_tsd_list_item_t *tsd;

    opal_mutex_lock(&tracked_lock);
    OPAL_LIST_FOREACH (tsd, &key->tsd_list, opal_tsd_list_item_t) {
        tsd->slots->items[key->id] = NULL;
    }
    if (UINT_MAX != key->id) {
        opal_bitmap_clear_bit(&tracked_ids, (int) key->id);
        if (0 == --tracked_count) {
            OBJ_DESTRUCT(&tracked_ids);
        }
    }
    opal_mutex_unlock(&tracked_lock);

    while (NULL != (tsd = (opal_tsd_list_item_t *) opal_list_remove_first(&key->tsd_list))) {
        if (NULL != key->user_destructor) {
            key->user_destructor(tsd->data);
        }
        OBJ_RELEASE(tsd);
    }
    OBJ_DESTRUCT(&key->tsd_list);
}

int opal_tsd_tracked_key_set(opal_tsd_tracked_key_t *key, void *p)
{
    assert(NULL != key);

    if (UINT_MAX == key->id) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    opal_tsd_tracked_slots_t *slots = NULL;
    opal_tsd_get(opal_tsd_tracked_native_key, (void **) &slots);
    if (NULL != slots && key->id < slots->size && NULL != slots->items[key->id]) {
        slots->items[key->id]->data = p;
        return OPAL_SUCCESS;
    }

    if (NULL == slots) {
        slots = (opal_tsd_tracked_slots_t *) calloc(1, sizeof(*slots));
        if (NULL == slots) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
        int rc = opal_tsd_set(opal_tsd_tracked_native_key, slots);
        if (OPAL_SUCCESS != rc) {
            free(slots);
            return rc;
        }
        opal_mutex_lock(&tracked_lock);
        slots->next = tracked_slots;
        tracked_slots = slots;
        opal_mutex_unlock(&tracked_lock);
    }

    opal_tsd_list_item_t *tsd = OBJ_NEW(opal_tsd_list_item_t);
    if (NULL == tsd) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }
    tsd->tracked_key = key;
    tsd->slots = slots;
    tsd->data = p;

    opal_mutex_lock(&tracked_lock);
    if (key->id >= slots->size) {
        unsigned int size = 2 * (key->id + 1);
        opal_tsd_list_item_t **items = (opal_tsd_list_item_t **) realloc(slots->items,
                                                                         size * sizeof(*items));
        if (NULL == items) {
            opal_mutex_unlock(&tracked_lock);
            OBJ_RELEASE(tsd);
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
        memset(items + slots->size, 0, (size - slots->size) * sizeof(*items));
        slots->items = items;
        slots->size = size;
    }
    slots->items[key->id] = tsd;
    opal_list_append(&key->tsd_list, &tsd->super);
    opal_mutex_unlock(&tracked_lock);

    return OPAL_SUCCESS;
}

void opal_tsd_tracked_key_set_destructor(opal_tsd_tracked_key_t *key,
                                         opal_tsd_destructor_t destructor)
{
    assert(NULL != key);
    key->user_destructor = destructor;
}

OBJ_CLASS_INSTANCE(opal_tsd_list_item_t, opal_list_item_t, NULL, NULL);
OBJ_CLASS_INSTANCE(opal_tsd_tracked_key_t, opal_object_t, opal_tsd_tracked_key_constructor,
                   opal_tsd_tracked_key_destructor);
