# Library mode

`hs-bindgen-cli preprocess --library DIR` binds a C library in one run and
gives every header under `DIR` its own Haskell modules. This page explains how
it does that, and why the obvious approaches fall short. It is written for
developers who know `hs-bindgen` but have not read the library mode code. The
[library mode manual page](../manual/low-level/usage/library-mode.md) describes
the feature for users.

The examples build up one small library, `geometry`, step by step. Each step is
a golden test of the `walkthrough` fixture. The headers are in
`hs-bindgen/test-artefacts/headers/library/walkthrough/`, and the output of
each step is in `hs-bindgen/test-artefacts/fixtures/library/walkthrough/`.

## What a run produces

The library starts with three headers. `point.h` declares a struct, a global
variable and a function. `shape.h` includes `point.h` and builds on it, and
`io/svg-export.h` includes `shape.h`. Without include guards and comments, they
read:

```c
// point.h
struct point {
  double x;
  double y;
};

extern const struct point point_origin;

double point_distance(const struct point *a, const struct point *b);

// shape.h
#include "point.h"

#define SHAPE_MAX_POINTS 64

struct shape {
  struct point *points;
  int count;
};

typedef int (*shape_filter)(const struct shape *shape, void *user);

struct shape *shape_new(int count);
int shape_count_matching(struct shape **shapes, int count, shape_filter filter, void *user);

void shape_for_each_point(struct shape *shape, void (*visit)(struct point *point, void *user), void *user);

// io/svg-export.h
#include "../shape.h"

int svg_export(const struct shape *shape, const char *path);
```

From the repository root, run `preprocess` with `--dry-run` to see which
modules and files these three headers would generate.

```bash
cabal run -v0 hs-bindgen-cli -- preprocess \
    -I hs-bindgen/test-artefacts/headers/library/walkthrough \
    --library hs-bindgen/test-artefacts/headers/library/walkthrough/geometry \
    --module Geometry \
    --unique-id org.example.geometry \
    --hs-output-dir generated \
    --gen-binding-spec-dir bindingspecs \
    --select-from-library-headers \
    --create-output-dirs \
    --dry-run \
    geometry/point.h \
    geometry/shape.h \
    geometry/io/svg-export.h
```

```
Geometry.Io.Svg_export: geometry/io/svg-export.h
Geometry.Point: geometry/point.h
Geometry.Shape: geometry/shape.h

bindingspecs/Geometry.Point.bindingspec.yaml
bindingspecs/Geometry.Shape.bindingspec.yaml
generated/Geometry/Callback.hs
generated/Geometry/Io/Svg_export/FunPtr.hs
generated/Geometry/Io/Svg_export/Safe.hs
generated/Geometry/Io/Svg_export/Unsafe.hs
generated/Geometry/Point.hs
generated/Geometry/Point/FunPtr.hs
generated/Geometry/Point/Global.hs
generated/Geometry/Point/Safe.hs
generated/Geometry/Point/Unsafe.hs
generated/Geometry/Shape.hs
generated/Geometry/Shape/FunPtr.hs
generated/Geometry/Shape/Safe.hs
generated/Geometry/Shape/Unsafe.hs
```

The first three lines pair each header with a *base module* (see
[Nomenclature](nomenclature.md)). Everything the run generates for one
header forms a *unit*. The unit for `shape.h` produces four Haskell modules
and one binding specification. Its types module takes the base name
`Geometry.Shape`. The others add a suffix, such as `Geometry.Shape.Safe`.

The `writeBindings` artefact uses `planOutput` to work out the paths for
the whole run and check for collisions before rendering any files. A dry
run lists the files that `writeBindings` queues for writing.

A header's base module name is the `--module` prefix followed by its path
below the library directory, so `io/svg-export.h` becomes
`Geometry.Io.Svg_export`. In each part of the path, dots are dropped and other
characters that a module name cannot contain become `_`. Leading characters
that are not letters or digits are dropped, a leading digit gets a `C` in
front, and the first letter is upper-cased. The test `layout/module_names` has
an example of each rule.

Add `geometry/_shape.h` to the input headers. Dropping the leading underscore
gives it the same base module as `shape.h`. Library mode reports the collision
before writing any files (absolute paths shortened).

```
Module name collision: .../geometry/_shape.h and .../geometry/shape.h both get the module name Geometry.Shape
  .../geometry/_shape.h writes Geometry.Shape.bindingspec.yaml, Geometry/Shape.hs
  .../geometry/shape.h writes Geometry.Shape.bindingspec.yaml, Geometry/Shape.hs, Geometry/Shape/FunPtr.hs, Geometry/Shape/Safe.hs, Geometry/Shape/Unsafe.hs
```

The check only counts units that would write at least one file. Here,
excluding the declarations in `_shape.h` still leaves a collision.
The backend groups callback instances by base module, so it assigns the
instances for `shape_filter` from `shape.h` to both units.

Library mode rejects two units with the same module name even when their files
do not overlap. Otherwise a header with only types and another with only
functions could write `Geometry/Shape.hs` and `Geometry/Shape/Safe.hs`, which
look like the bindings of a single header. A second check catches units that
write the same file under different module names.

The listing above also has one module that belongs to no header,
`Geometry.Callback`. It exists because of `shape_for_each_point`, whose
parameter is a function pointer type. Haskell code passes a callback for it
with `toFunPtr`, which needs a `ToFunPtr` instance for `Ptr Point -> Ptr Void
-> IO ()`. Any header of the library could spell the same function type, and
if each header's modules defined the instance, two modules would end up
defining it twice, leading to duplicate instances. So the instances of every
such type that mentions a library type live in one module, `<base>.Callback`.
No generated module imports `Geometry.Callback`, so user code that uses its
instances needs to import it.

A typedef callback such as `shape_filter` has no such problem. Its types,
`Shape_filter_Aux` and `Shape_filter`, belong to `shape.h`, and so do its
instances, in `Geometry.Shape`.

`--gen-binding-spec-dir` gives every unit with types a binding specification,
here for `Geometry.Point` and `Geometry.Shape`.

So far, the Haskell imports follow the C includes. Could we generate the
bindings one header at a time, starting with `point.h`?

## Forward declarations

Now add `canvas.h`. It uses `struct shape`, but declares it forward instead of
including `shape.h`:

```c
struct shape;

struct canvas {
  int width;
  int height;
  struct shape *selection;
};

void canvas_draw(struct canvas *canvas, const struct shape *shape);
```

The forward declaration is enough for C to accept the pointer in
`struct canvas`. To generate the Haskell binding, we need to know where
`struct shape` is defined. Following the includes from `canvas.h` would
never take us to `shape.h`. The reverse can happen too. A header can
include another header without using any of its declarations.

Both modes run the frontend once over all input headers. That lets it
match the forward declaration in `canvas.h` to the definition in `shape.h`.
The declaration use graph records that `struct canvas` uses `struct shape`.

After resolving binding specifications, the frontend assigns each active
declaration to a unit. In library mode, `struct shape` belongs to
`Geometry.Shape` because `shape.h` defines it. The same rule places
`struct canvas` in `Geometry.Canvas`. Declarations outside the library
directories and those without a header share the
[vendor unit](#vendor-declarations).
In single-header mode all declarations share one unit.

The frontend needs this assignment before it mangles names. It checks for
clashes within each base module, so two units with different base modules
can use the same Haskell name. It resolves instances and selects declarations
across all headers before the backend groups the selected declarations and
callback instances by unit.

Look at the two arguments of `canvas_draw` in `Geometry.Canvas.Safe`.
The first uses `Canvas` because the module imports its own types module,
`Geometry.Canvas`, unqualified. The second uses `Geometry.Shape.Shape`
because the type comes from another unit.

## Import cycles

Next come `layer.h` and `scene.h`. `scene.h` includes `layer.h`, which only
declares `struct scene` forward:

```c
// layer.h
#include "shape.h"

#define LAYER_MAX_SHAPES 32

struct scene;

struct layer {
  struct scene *scene;
  struct shape *shapes;
  int count;
};

typedef void (*layer_paint)(struct layer *layer, void *user);

void layer_paint_all(struct layer *layer, layer_paint paint, void *user);

// scene.h
#include "layer.h"

#define SCENE_MAX_SHAPES (LAYER_MAX_SHAPES * 8)

struct scene {
  struct layer *layers;
  int count;
};

struct scene *scene_new(void);
```

The includes form no cycle, but the declarations do, so `Geometry.Layer` and
`Geometry.Scene` need each other.

Library mode breaks the cycle with a [boot
file](https://downloads.haskell.org/ghc/latest/docs/users_guide/separate_compilation.html#mutually-recursive-modules-and-hs-boot-files).
A boot file `M.hs-boot` declares part of the module `M`: which types,
instances and values exist. Another module imports it with `import {-#
SOURCE #-} M`, and GHC compiles the boot file before the modules that use it.

Each types module in an import cycle gets a boot file, such as
`Geometry/Layer.hs-boot`:

```haskell
lAYER_MAX_SHAPES :: BG.CInt

data Layer

instance Eq Layer

instance BG.Generic Layer
```

GHC rejects pattern synonyms and type family instances in a boot file. The
missing type family instances include the `FFIType` equations, and since the
boot files can't include them, a types module seen through its boot file
cannot reduce `FFIType` at the argument and result types of a callback. To fix
that a `<M>.Callback` file is created with all the callback related code.

## Vendor declarations

A library usually uses types it does not declare. Single-header mode generates
whatever the selection keeps, wherever it is declared, in its one module.
Library mode does the same, but it puts the vendor declarations in one module,
`<base>.Vendor`. Without program slicing, and with the default selection
predicate, the selection keeps none of them, and a library declaration that
needs a vendor declaration is dropped with a `[select]` warning. With program
slicing, the selection keeps the vendor declarations that the library uses. A
selection predicate that matches a vendor header adds its declarations, with
or without slicing.

The vendor declarations form a unit like the others, so what this page says
about units applies to it too.

## Known limitations and future work

- **Flexible array members in an import cycle.** A struct whose flexible array
  member has the type of a cycle peer, such as `struct A { int n; struct B
  *items[]; };`, becomes a type synonym that refers to the peer. The boot
  file copies the synonym and imports the peer normally, not through its
  boot file, so GHC reports "Module graph contains a cycle".
- **Several `--library` directories.** When directories overlap, a header
  belongs to the first `--library` that contains it, so module names depend on
  the order of the flags. With `--library inc --library inc/geo`,
  `inc/geo/point.h` is `Lib.Geo.Point`, and with the order reversed it is
  `Lib.Point`.
- **The prescriptive binding specification** applies only when its `hsmodule`
  is the `--module` value, not the module of a header.
- **The dry run does not catch every filesystem error.** For example, a
  read-only output directory passes the dry run and then fails the real run.
