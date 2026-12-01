#include "HsFFI.h"
#include "gdextension_interface.h"
#include <stdio.h>

static void flib_init() __attribute__((constructor));
static void flib_init() {
  static char *argv[] = {"libecho-hello-plugin.so", "+RTS", "-N", 0},
              **argv_ = argv;
  static int argc = sizeof(argv) / sizeof(argv[0]) - 1;
  hs_init(&argc, &argv_);
}

static void flib_fini() __attribute__((destructor));
static void flib_fini() { hs_exit(); }

extern HsWord8
haskellGDExtensionInit(GDExtensionInterfaceGetProcAddress p_get_proc_address,
                       GDExtensionClassLibraryPtr p_library,
                       GDExtensionInitialization *r_initialization);

/* Helpers for FLib.hs: C knows the layout of the structs from the header. */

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

GDExtensionBool __attribute((visibility("default")))
godot_haskell_entry(GDExtensionInterfaceGetProcAddress p_get_proc_address,
                    GDExtensionClassLibraryPtr p_library,
                    GDExtensionInitialization *r_initialization) {
  printf("[C STUB] Godot engine called 'godot_haskell_entry'.\n");

  return haskellGDExtensionInit(p_get_proc_address, p_library,
                                r_initialization);
}
