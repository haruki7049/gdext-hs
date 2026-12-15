/* Helpers for the Haskell modules: C knows the layout of the structs from the
 * generated header. */
#include "gdextension_interface.h"
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#endif

/* Identifies the calling OS thread. */
uintptr_t hs_gd_thread_id(void) {
#ifdef _WIN32
  return (uintptr_t)GetCurrentThreadId();
#else
  return (uintptr_t)pthread_self();
#endif
}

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

/* The queue is never freed: the finalizers of handles may run after the store is
 * closed, until the runtime exits. */
struct hs_gd_queue *hs_gd_queue_new(void) {
  struct hs_gd_queue *queue = calloc(1, sizeof(struct hs_gd_queue));
  if (queue)
    queue->open = 1;
  return queue;
}

/* The environment of the finalizer of one handle. */
struct hs_gd_released *hs_gd_released_new(struct hs_gd_queue *queue, intptr_t key) {
  struct hs_gd_released *released = malloc(sizeof(struct hs_gd_released));
  if (released) {
    released->next = NULL;
    released->queue = queue;
    released->key = key;
  }
  return released;
}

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

/* The key of a queued value, or -1 when the queue is empty. Only one thread may
 * take values. */
intptr_t hs_gd_queue_take(struct hs_gd_queue *queue) {
  struct hs_gd_released *first = __atomic_load_n(&queue->first, __ATOMIC_ACQUIRE);
  do {
    if (!first)
      return -1;
  } while (!__atomic_compare_exchange_n(&queue->first, &first, first->next, 1,
                                        __ATOMIC_ACQUIRE, __ATOMIC_ACQUIRE));
  intptr_t key = first->key;
  free(first);
  return key;
}

/* Later finalizers queue nothing, and the queued values are dropped. */
void hs_gd_queue_close(struct hs_gd_queue *queue) {
  __atomic_store_n(&queue->open, 0, __ATOMIC_SEQ_CST);
  /* A finalizer does not wait for anything, so this ends at once. */
  while (__atomic_load_n(&queue->running, __ATOMIC_SEQ_CST) > 0)
    ;
  while (hs_gd_queue_take(queue) >= 0)
    ;
}

void hs_gd_fill_initialization(
    GDExtensionInitialization *r_initialization,
    GDExtensionInitializationLevel minimum_level,
    GDExtensionInitializeCallback initialize,
    GDExtensionDeinitializeCallback deinitialize) {
  r_initialization->minimum_initialization_level = minimum_level;
  r_initialization->userdata = NULL;
  r_initialization->initialize = initialize;
  r_initialization->deinitialize = deinitialize;
}

const char *hs_gd_version_string(
    GDExtensionInterfaceGetGodotVersion2 get_godot_version2) {
  GDExtensionGodotVersion2 version;
  get_godot_version2(&version);
  return version.string;
}

void hs_gd_register_class(
    GDExtensionInterfaceClassdbRegisterExtensionClass5 register_class,
    GDExtensionClassLibraryPtr p_library,
    GDExtensionConstStringNamePtr class_name,
    GDExtensionConstStringNamePtr parent_name,
    GDExtensionClassCreateInstance2 create_instance,
    GDExtensionClassFreeInstance free_instance,
    GDExtensionClassGetVirtual2 get_virtual) {
  GDExtensionClassCreationInfo5 info = {
      .is_exposed = 1,
      /* Do not run the callbacks inside the editor. */
      .is_runtime = 1,
      .create_instance_func = create_instance,
      .free_instance_func = free_instance,
      .get_virtual_func = get_virtual,
  };
  register_class(p_library, class_name, parent_name, &info);
}

void hs_gd_create_callable(
    GDExtensionInterfaceCallableCustomCreate2 create,
    GDExtensionUninitializedTypePtr r_callable,
    void *userdata,
    void *token,
    uint64_t object_id,
    GDExtensionCallableCustomCall call,
    GDExtensionCallableCustomIsValid is_valid,
    GDExtensionCallableCustomFree release,
    GDExtensionCallableCustomGetArgumentCount argument_count) {
  GDExtensionCallableCustomInfo2 info = {
      .callable_userdata = userdata,
      .token = token,
      .object_id = object_id,
      .call_func = call,
      .is_valid_func = is_valid,
      .free_func = release,
      .get_argument_count_func = argument_count,
  };
  create(r_callable, &info);
}

int hs_gd_property_info_size(void) { return (int)sizeof(GDExtensionPropertyInfo); }

void hs_gd_fill_property_info(
    GDExtensionPropertyInfo *r_info,
    int type,
    GDExtensionStringNamePtr name,
    GDExtensionStringNamePtr class_name,
    uint32_t hint,
    GDExtensionStringPtr hint_string,
    uint32_t usage) {
  r_info->type = (GDExtensionVariantType)type;
  r_info->name = name;
  r_info->class_name = class_name;
  r_info->hint = hint;
  r_info->hint_string = hint_string;
  r_info->usage = usage;
}

/* infos[0] describes the result, and the arguments follow. */
void hs_gd_register_method(
    GDExtensionInterfaceClassdbRegisterExtensionClassMethod register_method,
    GDExtensionClassLibraryPtr p_library,
    GDExtensionConstStringNamePtr class_name,
    GDExtensionStringNamePtr method_name,
    GDExtensionClassMethodCall call,
    GDExtensionClassMethodPtrCall ptrcall,
    GDExtensionBool has_return,
    GDExtensionPropertyInfo *infos,
    uint32_t argument_count) {
  GDExtensionClassMethodArgumentMetadata metadata[argument_count + 1];
  for (uint32_t i = 0; i <= argument_count; i++)
    metadata[i] = GDEXTENSION_METHOD_ARGUMENT_METADATA_NONE;
  GDExtensionClassMethodInfo info = {
      .name = method_name,
      .call_func = call,
      .ptrcall_func = ptrcall,
      .method_flags = GDEXTENSION_METHOD_FLAGS_DEFAULT,
      .has_return_value = has_return,
      .return_value_info = &infos[0],
      .argument_count = argument_count,
      .arguments_info = &infos[1],
      .arguments_metadata = metadata,
  };
  register_method(p_library, class_name, &info);
}

void hs_gd_register_main_loop_callbacks(
    GDExtensionInterfaceRegisterMainLoopCallbacks register_callbacks,
    GDExtensionClassLibraryPtr p_library,
    GDExtensionMainLoopShutdownCallback shutdown) {
  GDExtensionMainLoopCallbacks callbacks = {
      .startup_func = NULL,
      .shutdown_func = shutdown,
      .frame_func = NULL,
  };
  register_callbacks(p_library, &callbacks);
}
