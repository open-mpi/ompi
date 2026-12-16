/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Dezhen Lu.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/* Use more tracked keys than there are native thread-specific data keys. */

#include "opal_config.h"

#include <pthread.h>
#include <stdint.h>
#include <stdio.h>

#include "opal/constants.h"
#include "opal/mca/threads/tsd.h"
#include "opal/runtime/opal.h"
#include "support.h"

/* PTHREAD_KEYS_MAX is 1024 on Linux and 512 on macOS */
#define NKEYS 4096

static opal_tsd_tracked_key_t *keys[NKEYS];
static int destroyed = 0;

static void destructor(void *value)
{
    (void) value;
    ++destroyed;
}

static void create_key(int i)
{
    keys[i] = OBJ_NEW(opal_tsd_tracked_key_t);
    opal_tsd_tracked_key_set_destructor(keys[i], destructor);
}

/* count the keys that do not hold i + offset for the calling thread */
static int set_and_check(uintptr_t offset)
{
    int errors = 0;
    void *value;

    for (int i = 0; i < NKEYS; ++i) {
        if (OPAL_SUCCESS != opal_tsd_tracked_key_set(keys[i], (void *) (i + offset))) {
            ++errors;
        }
    }
    for (int i = 0; i < NKEYS; ++i) {
        opal_tsd_tracked_key_get(keys[i], &value);
        errors += ((uintptr_t) value != i + offset);
    }

    return errors;
}

static void *thread_main(void *arg)
{
    int *errors = (int *) arg;
    void *value;

    for (int i = 0; i < NKEYS; ++i) {
        opal_tsd_tracked_key_get(keys[i], &value);
        *errors += (NULL != value);
    }
    *errors += set_and_check(NKEYS + 1);

    return NULL;
}

/* threads that stay alive while all keys are destroyed and new ones created */
#define NWAITERS 4
#define NCYCLES  100

static opal_tsd_tracked_key_t *cycle_key;

/* a barrier for NWAITERS + 1 threads, macOS has no pthread_barrier_t */
static pthread_mutex_t barrier_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t barrier_cond = PTHREAD_COND_INITIALIZER;
static int barrier_count = 0, barrier_round = 0;

static void barrier_wait(void)
{
    pthread_mutex_lock(&barrier_lock);
    int round = barrier_round;
    if (NWAITERS + 1 == ++barrier_count) {
        barrier_count = 0;
        ++barrier_round;
        pthread_cond_broadcast(&barrier_cond);
    }
    while (round == barrier_round) {
        pthread_cond_wait(&barrier_cond, &barrier_lock);
    }
    pthread_mutex_unlock(&barrier_lock);
}

static void *waiter_main(void *arg)
{
    int *errors = (int *) arg;
    void *value;

    for (int i = 0; i < NCYCLES; ++i) {
        barrier_wait();
        opal_tsd_tracked_key_get(cycle_key, &value);
        *errors += (NULL != value);
        *errors += (OPAL_SUCCESS != opal_tsd_tracked_key_set(cycle_key, errors));
        opal_tsd_tracked_key_get(cycle_key, &value);
        *errors += ((void *) errors != value);
        barrier_wait();
    }

    return NULL;
}

static void cycle_the_last_key(void)
{
    pthread_t threads[NWAITERS];
    int errors[NWAITERS] = {0};

    for (int t = 0; t < NWAITERS; ++t) {
        pthread_create(&threads[t], NULL, waiter_main, &errors[t]);
    }
    for (int i = 0; i < NCYCLES; ++i) {
        cycle_key = OBJ_NEW(opal_tsd_tracked_key_t);
        barrier_wait();
        barrier_wait();
        OBJ_RELEASE(cycle_key);
    }
    for (int t = 0; t < NWAITERS; ++t) {
        pthread_join(threads[t], NULL);
        test_verify_int(0, errors[t]);
    }
}

int main(int argc, char **argv)
{
    pthread_t thread;
    int errors = 0, stale = 0;
    void *value;

    test_init("opal_tsd_tracked_key_t");

    /* before opal_init_util(), which creates tracked keys of its own, so that
     * the key of this test is the last one */
    cycle_the_last_key();

    if (OPAL_SUCCESS != opal_init_util(&argc, &argv)) {
        test_failure("opal_init_util failed");
        return test_finalize();
    }

    for (int i = 0; i < NKEYS; ++i) {
        create_key(i);
    }
    test_verify_int(0, set_and_check(1));

    pthread_create(&thread, NULL, thread_main, &errors);
    pthread_join(thread, NULL);
    test_verify_int(0, errors);
    /* one destructor call for each value of the thread that exited */
    test_verify_int(NKEYS, destroyed);

    /* destroying keys destroys the values of the threads still running, and a
     * new key must not see the value of an old one */
    for (int i = 0; i < NKEYS; i += 2) {
        OBJ_RELEASE(keys[i]);
    }
    test_verify_int(NKEYS + NKEYS / 2, destroyed);
    for (int i = 0; i < NKEYS; i += 2) {
        create_key(i);
        opal_tsd_tracked_key_get(keys[i], &value);
        stale += (NULL != value);
    }
    test_verify_int(0, stale);

    for (int i = 0; i < NKEYS; ++i) {
        OBJ_RELEASE(keys[i]);
    }
    test_verify_int(2 * NKEYS, destroyed);

    opal_finalize_util();

    /* finalize deleted the native key, a later key creates it again */
    if (OPAL_SUCCESS != opal_init_util(&argc, &argv)) {
        test_failure("opal_init_util failed");
        return test_finalize();
    }
    create_key(0);
    opal_tsd_tracked_key_get(keys[0], &value);
    test_verify_int(1, NULL == value);
    test_verify_int(OPAL_SUCCESS, opal_tsd_tracked_key_set(keys[0], &errors));
    opal_tsd_tracked_key_get(keys[0], &value);
    test_verify_int(1, &errors == value);
    OBJ_RELEASE(keys[0]);
    opal_finalize_util();

    return test_finalize();
}
