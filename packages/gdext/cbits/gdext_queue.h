/* The layout of the queue of released handle values, which the C finalizer in
 * gdext.c and the Haskell module Godot.Queue (through hsc2hs) both read from
 * this header, so that the two sides cannot disagree about it. */
#ifndef GDEXT_QUEUE_H
#define GDEXT_QUEUE_H

#include <stdint.h>

/* The values of a handle store which Haskell no longer refers to.
 *
 * The finalizer of a handle is a C function, which the garbage collector runs
 * before the collection returns: a value is queued as soon as a collection finds
 * that nothing refers to it. Finalizers may run on any thread, and while the
 * owner of the store takes values from the queue, so the queue is a lock-free
 * stack with one consumer. */
struct hs_gd_released {
  struct hs_gd_released *next;
  struct hs_gd_queue *queue;
  intptr_t key;
};

struct hs_gd_queue {
  struct hs_gd_released *first;
  int open;
  /* The finalizers which have begun and not yet finished. */
  int running;
};

#endif
