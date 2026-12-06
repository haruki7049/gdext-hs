/* Helpers for the Haskell modules: C knows the layout of the structs from the
 * generated header. */
#include "gdextension_interface.h"
#include <stddef.h>
#include <stdint.h>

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
    GDExtensionCallableCustomFree release) {
  GDExtensionCallableCustomInfo2 info = {
      .callable_userdata = userdata,
      .token = token,
      .object_id = object_id,
      .call_func = call,
      .is_valid_func = is_valid,
      .free_func = release,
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
