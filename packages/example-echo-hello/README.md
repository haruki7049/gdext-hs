# example-echo-hello

A GDExtension written in Haskell that says hello, and lets it echo. It registers
the `HelloEcho` node, which is the main scene of the project:

- a label greets you, and another one shows facts about the running engine
- polygons fly in from random places and assemble the word HELLO
- a wave of color, size and tilt runs through the word
- rings and faded copies of the word spread behind it, like echoes
- an echo message is printed every 1.5 seconds

The bindings, the loading of the extension and the header generation come from the
`gdext` package. Its bindings to the engine are generated, and this example calls
them directly.

## Development

Enter the development shell with `nix develop` (or direnv) at the repository
root, then run the following in this directory.

```sh
# Required once after a fresh checkout
just import

# Build the library and run the project
just run
```

Set the `GODOT` environment variable to generate the GDExtension header from a
Godot executable other than the `godot` in `PATH`.

## Distribution

Build an exported game for Linux x86_64. This requires `podman` on the host.

```sh
just dist
```

Ship every file in `dist-game/` together, and start the game with
`echo-hello.x86_64`.

- The first run downloads the build image, Godot and its export templates.
- The game needs glibc 2.34 or later.
- Only release builds are exported.
- License notices of the bundled libraries are not included. Add them before
  distributing the game.

## Layout

| Path | Description |
| --- | --- |
| `haskell/src/Game.hs` | The `HelloEcho` node |
| `haskell/src/Game/Font.hs` | Bitmap letters of HELLO |
| `haskell/plugin/Extension.hs` | Entry point: the classes to register |
| `../../packages/gdext/` | Bindings, loading of the extension, header generation |
| `godot/` | Godot project |
| `packaging/` | Container image and script behind `just dist` |

## Using the bindings

The build of `gdext` generates these modules from `extension_api.json` of the
local Godot executable, under `dist-newstyle`.

| Module | Functions | Example |
| --- | --- | --- |
| `Godot.Classes.A` to `Z` | Methods, constructors and singletons of classes | `node2DSetPosition` |
| `Godot.Builtin.A` to `Z` | Functions of the built-in types | `vector2Length` |
| `Godot.Utility` | Utility functions | `gdRandfRange` |
| `Godot.Enums.A` to `Z` | Enumerations and the flags of bit fields | `HorizontalAlignmentCenter` |
| `Godot.Virtuals.A` to `Z` | Virtual methods which a class can implement | `nodeVirtualProcess` |
| `Godot.ClassTags` | The classes of the engine as parents | `node2DClass` |
| `Godot.Variant` | The `Variant` type | `VariantString` |
| `Godot.Types` | `Vector2`, `Color` and the other types of values | `Rect2` |
| `Godot.ClassTypes` | The types of the objects of the classes | `Node2D` |
| `Godot.Kinds.A` to `Z` | Which class of a group an object is of | `inputEventKind` |
| `Godot.Signals.A` to `Z` | Signals of the classes | `sceneTreeTimerSignalTimeout` |
| `Godot.Api` | Every module above in one | |

The letter of a module is the first one of the class or type name. A method
takes the object first. Names are made of the class or type name and the name in
Godot; utility functions start with `gd`.

Every function which calls into the engine is an action of `GodotM`, from
`Godot.Core`. It is an `IO` action which knows the context of the extension, so no
call takes it. The setup of an extension and the virtual methods of its classes
are written in this monad:

```haskell
ready :: Node2D -> GodotM State
ready node = do
  label <- newLabel
  labelSetHorizontalAlignment label HorizontalAlignmentCenter
  nodeAddChild node (Just label) False NodeInternalModeDisabled
  pure (State label)
```

- `liftIO` runs other `IO` actions. Functions which work in any `MonadIO`, such
  as those of `UnliftIO.IORef` and of `hswlroots`, need no `liftIO`.

- `GodotM` is a `MonadUnliftIO`: `withRunInIO` gives `IO` callbacks, such as
  exception handlers, the means to call into the engine, and libraries written
  for `MonadUnliftIO` take actions of `GodotM` as callbacks. They have to run on
  the thread of the engine.

- An enumeration of the engine is a data type whose constructors are named after
  the type and the value. The constructor for the numbers which the bindings do
  not know is not exported, so a `case` needs a wildcard. `toRaw` and `fromRaw`
  of `Godot.Enumeration` convert from and to numbers, such as those in a
  `Variant`. Values are ordered by their numbers, so they can be keys of a
  `Map`. The flags of a bit field are combined with `flags`.

- The library keeps the state of a class. With `AtReady` it is made in `_ready`,
  and the virtual methods get a `Ref` to it, which `getState`, `modifyState` and
  `updateState` read and change. Methods which come before `_ready` are
  implemented with `beforeReady`, and get the object instead.

- A virtual method is implemented with its description, as in
  `virtual nodeVirtualProcess process`, where `process` is a
  `Ref State -> Double -> GodotM ()`. The description fixes the types of the
  arguments and of the result, and the parent class has to be the one of the
  method or derived from it, so mistakes do not compile. A call which does not reach an
  implementation, because there is no
  state yet or the implementation failed, yields zero, an empty value or a null
  object.

- Virtual methods with pointers among their arguments or results have no
  description. `unsafeVirtual` implements them with the raw pointers, and
  `unsafeEngineClass` names a parent which has no value, such as another class of
  an extension. Nothing checks either of them.

- An object has the type of its class, such as `Label` or `Node2D`, and a function
  takes the objects of the classes derived from the one it names; `asNode` and
  the like take an object as one of an ancestor class. Where there can be no
  object, as for a result which the engine may leave out, the type is a `Maybe`.
  `castTo` and the functions of `Godot.Kinds.A` to `Z` find out the class of an
  object.

- A class of an extension registers methods, properties and signals of its own
  with `Godot.Member` and `Godot.Signal`, which scripts can use. `startTask` and
  `await` of `Godot.Task` write code which waits for a signal and goes on
  afterwards, as `await` does in GDScript. This example waits for a timer of the
  tree to print the echo messages. `Godot.Callable` makes callables from
  functions which return values, such as for `Array.sort_custom`.

- `RefCounted` objects and values such as arrays are released automatically.

- Other objects created with a `new` function have to be freed with
  `destroyObject`, unless the engine takes them over, for example as children of
  a node.

- Dividing an integer vector by zero crashes the process.

- Creating an editor class in a game, or a second instance of a server or
  singleton class, can crash the engine.

The memory layouts assume a 64-bit Godot with single-precision vectors.
