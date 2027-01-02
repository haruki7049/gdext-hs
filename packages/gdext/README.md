# gdext

Bindings to GDExtension for Haskell. With them a project of Godot 4.5 or later loads a
Haskell library as an extension, which registers classes that implement virtual
methods, and has methods, properties and signals of their own, and which calls
into the engine.

## What it provides

- Bindings to the classes, built-in types, utility functions and enumerations of
  the engine, generated at build time (see below).
- Registration of classes of the extension, which keep a Haskell state per
  object: `Godot.Class`.
- Methods, properties and signals of those classes for scripts, and connection
  of Haskell functions to signals: `Godot.Member`, `Godot.Signal`.
- `Godot.Task`: code which waits for a signal and goes on afterwards, like
  `await` in GDScript.
- `Godot.Callable`: callables made from Haskell functions.
- `Godot.Extension`: the entry point which Godot loads.

Every call into the engine is an action of `GodotM` from `Godot.Core`, an `IO`
action which knows the context of the extension.

## Generated modules

The build runs `godot --dump-extension-api-with-docs` and
`--dump-gdextension-interface` and generates the modules from the result, so
the bindings match the Godot which builds them. The `godot` in `PATH` is used,
unless the `GODOT` environment variable names another executable.

| Module | Contents |
| --- | --- |
| `Godot.Classes.A` to `Z` | Methods, constructors and singletons of classes |
| `Godot.Builtin.A` to `Z` | Functions of the built-in types |
| `Godot.Utility` | Utility functions |
| `Godot.Enums.A` to `Z` | Enumerations and flags |
| `Godot.Virtuals.A` to `Z` | Virtual methods which a class can implement |
| `Godot.Types`, `Godot.Variant` | Types of values such as `Vector2` and `Color`, and the `Variant` type |
| `Godot.ClassTags`, `Godot.ClassTypes` | Classes as parents, and the types of their objects |
| `Godot.Kinds.A` to `Z`, `Godot.Signals.A` to `Z` | Which class an object is of, and the signals of the classes |
| `Godot.Api` | All of the above |

The letter of a module is the first one of the class or type name.

## Writing an extension

An extension is a Cabal `foreign-library` of type `native-shared`, linked with
`-threaded`, which depends on `gdext`. Its entry module says which classes to
register, and exports the entry point with Template Haskell:

```haskell
{-# LANGUAGE TemplateHaskell #-}

module Extension () where

import Game (helloEcho)
import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)

setup :: Setup
setup version = registerClass (helloEcho version)

$(exportExtension "godot_haskell_entry" 'setup)
```

A class is a `ClassSpec`. This one is a `Node2D` which reads its `_process`:

```haskell
helloEcho :: String -> ClassSpec Hello
helloEcho _ =
  ClassSpec
    { thisClass = extensionClass "HelloEcho" node2DClass id,
      lifecycle = AtReady ready,
      virtuals = [virtual nodeVirtualProcess process],
      methods = [],
      signals = []
    }
```

`Hello` is the state of a node, and `id` says that the class has no type of its
own beyond its parent's (`Godot.Class` shows how to give it one). `ready` and
`process` are written as in the
[`example-echo-hello`](../example-echo-hello/README.md), whose
[`Game.hs`](../example-echo-hello/haskell/src/Game.hs) is a complete class.

## Loading it

Godot finds the library through a `.gdextension` file in the project, whose
`entry_symbol` is the first argument of `exportExtension`:

```ini
[configuration]
entry_symbol = "godot_haskell_entry"
compatibility_minimum = "4.5"

[libraries]
linux.x86_64 = "res://bin/linux/libecho-hello-plugin.so"
macos.arm64 = "res://bin/macos/libecho-hello-plugin.dylib"
```

Build the library with `cabal build`, copy the file which
`cabal list-bin <package>:<foreign-library>` prints to the path above, and open
the project. A fresh project has to be imported once with an extension list,
without which Godot crashes on the first import of a project whose extension
registers a class (godotengine/godot#111645); the `justfile` of the example does
it:

```sh
mkdir -p godot/.godot
echo 'res://echo-hello.gdextension' > godot/.godot/extension_list.cfg
godot --headless --path godot --import
```

## Reloading it in the editor

With `reloadable = true` under `[configuration]` of the `.gdextension` file, the
editor reloads the library after it has been built again. Objects stay, and the
engine restores the properties which it stores; every Haskell state is made
anew, by the function of its `Lifecycle`:

- `AtCreation` and `AtCreationWith` make it before the properties are restored.
- `AtReady` makes it after that, if the node has been ready. `_ready` itself is
  not called again.
- The action of `exportExtensionEarly` does not run again.

Before the library is unloaded, `beforeUnload` in the `virtuals` of a class runs
for every object of it which has a state. Stop there whatever may call back into
the library, such as a listener of a C library. It also runs when Godot quits,
for the objects which are still alive then.

A `Callable` made by Haskell which a script still holds across the reload is no
longer valid: `is_valid` returns `false` and calling it fails. Make it again
after the reload. This works on Linux and macOS on x86_64 and aarch64.

## Several extensions

The extensions written in Haskell which one Godot process loads share one GHC
runtime. When a second one is loaded, gdext keeps their libraries loaded until
Godot exits, as unloading one of them would crash or hang Godot. Reloading still
runs, but with the old code: restart the editor after building one of them. All
of them have to be built with the same GHC and the same build of gdext and of
the other Haskell packages which they share.

## Notes

- The memory layouts assume a 64-bit Godot with single-precision vectors.
- The versions of Godot and GHC which the bindings are tested with are listed in
  the [README of the repository](../../README.md#supported-versions).
