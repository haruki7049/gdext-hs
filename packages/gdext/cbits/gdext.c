/* The finalizer of a handle. It stays in C because the garbage collector runs
 * it, and a finalizer must not enter the Haskell runtime. The rest of the glue
 * to the engine is in the Haskell modules. */
#include "gdext_queue.h"
#include <stdlib.h>

/* The finalizer of a handle. It must not call into the engine or the Haskell
 * runtime. */
void hs_gd_handle_finalizer(struct hs_gd_released *released, void *value) {
  (void)value;
  struct hs_gd_queue *queue = released->queue;
  /* Closing the queue waits for the finalizers which are running, so one which
   * sees the queue open finishes queuing before the close drains it. The
   * sequentially consistent operations order the increment before the read of
   * `open`. */
  __atomic_add_fetch(&queue->running, 1, __ATOMIC_SEQ_CST);
  if (__atomic_load_n(&queue->open, __ATOMIC_SEQ_CST)) {
    struct hs_gd_released *first =
        __atomic_load_n(&queue->first, __ATOMIC_RELAXED);
    do {
      released->next = first;
    } while (!__atomic_compare_exchange_n(&queue->first, &first, released, 1,
                                          __ATOMIC_RELEASE, __ATOMIC_RELAXED));
  } else {
    free(released);
  }
  __atomic_sub_fetch(&queue->running, 1, __ATOMIC_SEQ_CST);
}
