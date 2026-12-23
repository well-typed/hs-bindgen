# Revision history for hs-bindgen

## ?.?.?.? -- YYYY-mm-dd

### Breaking changes

* `HeaderPathPredicate` has a new constructor, `FromLibraryHeaders`. Pattern
  matches on `HeaderPathPredicate` must handle it.

* Require `c-expr-runtime` 0.2. Generated macros applied to a pointer now
  advance it by elements of the pointee type, as in C, not by bytes; for
  example, `PTR_TO_FIELD(ptr) ptr + 4` applied to a `Ptr CInt` advances by 16
  bytes. Applied to a `Ptr ()`, or a pointer to an opaque type, they no
  longer typecheck. See [issue #2306][is-2306].

[is-2306]: https://github.com/well-typed/hs-bindgen/issues/2306

* `ByCategory` has a new field, `cCallback`. It holds the code behind
  callbacks that moves to a callback module in library mode. In Template
  Haskell mode it is always empty. Code that builds
  a `ByCategory` by hand must now set `cCallback`, for example to
  `IncludeTermCategory def`. `useSafeCategory`, `useUnsafeCategory`,
  `useFunPtrCategory` and `def` already set it.

* Headers that the root header does not reach by an `#include` are now
  rejected with an error: headers loaded with the `-include` or `-include-pch`
  Clang options, by `#import`, or by Clang modules. Previously, `-include` and
  Clang modules crashed with `ClangRealPathException`, `#import` panicked
  ("Unable to parse #include"), and every declaration of a precompiled header
  failed to parse. See [issue #2323][is-2323].

[is-2323]: https://github.com/well-typed/hs-bindgen/issues/2323

* For external bindings that do not specify an FFI type, `hs-bindgen` no longer
  assumes the FFI type of the underlying C type. Function bindings that
  reference such an external binding will be dropped with a warning ("... has no
  FFI type ...") as a result, unless the external binding is a struct, union or
  complex value. External bindings should therefore always specify an FFI type
  if it is intended to be used in a `foreign import`. See [issue #2368][is-2368]

[is-2368]: https://github.com/well-typed/hs-bindgen/issues/2368

* A function that passes an argument or returns a result by value is now bound
  only if their types have the instances the serialisation needs: `StaticSize`
  and `WriteRaw` for an argument, and `StaticSize` and `ReadRaw` for a result,
  instead of `Storable`. Otherwise, it is not bound, with a warning ("Cannot
  serialise function arguments or result"). Previously, `hs-bindgen` did not
  check, and the generated code did not compile; for example, for an opaque
  `struct`, or a `struct` with a flexible array member. Since `Storable` is no
  longer needed, functions returning the read-only `struct tm` of the standard
  library binding specification are now bound. To keep binding such functions,
  list these instances in the external binding specifications of their types;
  previously, the Haskell type having `Storable` sufficed. See [issue
  #786][is-786].

[is-786]: https://github.com/well-typed/hs-bindgen/issues/786

* Translate a C `void` type to a Haskell `()` type regardless of context.
  Previously, `void` would either be translated to an opaque Haskell type or a
  `Void` Haskell type. See [issue #1968][is-1968]. This also affects FFI types,
  and function pointer instances, which now use pointers to `()` instead of
  pointers to `Void`. The changes are visible in generated code and generated
  external binding specifications.

[is-1968]: https://github.com/well-typed/hs-bindgen/issues/1968

* An external binding specification must list `Bitfield` for a type used as
  the type of a bit-field; previously, the Haskell type having it sufficed.
  Otherwise, a `struct` with such a bit-field gets no `ReadRaw`, `WriteRaw`,
  `Storable` and `IsStruct` instances, and a `union` no `HasField` and
  `HasFieldCompat` instances for the bit-field, which previously needed
  `Storable` of its type, not `Bitfield`. See [issue #1621][is-1621].

* Remove the command `hs-bindgen-cli gen-tests`. It never worked: every
  invocation failed with an error. Generating tests remains planned; see [issue
  #22][is-22].

[is-22]: https://github.com/well-typed/hs-bindgen/issues/22

* `Config` has a new field, `assertLayout`; see "New features". Code that builds
  a `Config` without `def` must now set it, for example to `DoNotAssertLayout`.

### New features

* With the new option `--assert-layout`, or the field `assertLayout` of `Config`
  in Template Haskell mode, the bindings contain C assertions of their sizes,
  alignments and field offsets. Bindings generated for another platform, or
  another version of the header, then fail to compile if the memory layout
  differs; previously, they silently accessed the wrong bytes. The option is off
  by default. See the [portability][manual-portability] manual page.

[manual-portability]: https://github.com/well-typed/hs-bindgen/blob/main/manual/low-level/usage/portability.md#detecting-a-layout-mismatch

- Macro fallback: macros that the macro language fails to handle can be
  exported as their tokens instead of being dropped. Which macros fall back is
  decided by a predicate, matched like the selection predicate:
  `--macro-fallback-all`, `--macro-fallback-by-decl-name`, and so on, or the
  `macroFallback` field of the configuration in Template Haskell mode. By
  default, all failed macros are dropped, and none falls back. A new frontend
  pass, `apply-macro-fallback`, makes the decision. See [issue #368][is-368]
  and the [macros][manual-macros] manual page.

[is-368]: https://github.com/well-typed/hs-bindgen/issues/368
[manual-macros]: https://github.com/well-typed/hs-bindgen/blob/main/manual/low-level/translation/macros.md#macro-fallback

* A block now gets the instances of a pointer (`Eq`, `Ord`, `Show`,
  `Storable`, `StaticSize`, `ReadRaw` and `WriteRaw`), and so do the
  `typedef`s of block types. A `struct` or `union` with a block field now gets
  these instances as well, and functions taking or returning it by value are
  now generated. See [issue #2408][is-2408].

[is-2408]: https://github.com/well-typed/hs-bindgen/issues/2408

* `hs-bindgen-cli preprocess --dry-run` checks the output files as a real
  `hs-bindgen` run does, then writes no files and creates no directories. On
  standard output, it prints one line per base module with the headers that
  contain a declaration with a binding, for example `M: b.h, a.h`, and then
  the path of every file it would write. In library mode, each header with
  modules gets a line of its own. See the [invocation][manual-invocation]
  manual page.

[manual-invocation]: https://github.com/well-typed/hs-bindgen/blob/main/manual/low-level/usage/invocation.md#module-generation

* `hs-bindgen-cli preprocess --library DIR` binds a C library in one run. Each
  header under `DIR` that the input headers include, directly or indirectly,
  gets its own set of modules. `--library` is repeatable. See [issue
  #742][is-742] and the [library mode][manual-library-mode] manual page.
  * The module names follow the header path below `DIR`: `DIR/geo/point.h`
    gets `<Module>.Geo.Point`, and sub-modules such as
    `<Module>.Geo.Point.Safe`. Each type lives in the module of the header that
    defines it.
  * Types modules whose types refer to each other import each other with
    `{-# SOURCE #-}`, and get boot files.
  * Callback modules hold `ToFunPtr`/`FromFunPtr` instances:
    `<Module>.Callback`, and one per header with a boot file. No generated
    module imports them, so import them where you need the instances.
  * The declarations that the selection keeps from outside the `--library`
    directories, usually types that `--enable-program-slicing` pulls in, go to
    one module, `<Module>.Vendor`.
  * `--gen-binding-spec-dir` writes a binding specification for each header
    with types. Each entry gives its header relative to the `-I` directories.
  * The run stops before writing anything when two headers, or a header and
    `<Module>.Vendor`, get the same module name or write the same file.
  * Selection predicates use the CLI headers as main headers, the same as
    single-header mode. Use `--select-from-library-headers` to select every
    header under `--library`.

[is-742]: https://github.com/well-typed/hs-bindgen/issues/742
[manual-library-mode]: https://github.com/well-typed/hs-bindgen/blob/main/manual/low-level/usage/library-mode.md

* All `void` C types are now supported in function results. This includes
  `typedef`s, macro types, and qualifiers on top the `void` type. They are
  translated to (newtypes of) `()` and their FFI type is
  `HsBindgen.Runtime.Support.Unit` (a short-hand for `()`) by default. See
  [issue #2361][is-2361].

[is-2361]: https://github.com/well-typed/hs-bindgen/issues/2361

### Minor changes

* Single-header mode and library mode now share a pipeline for generating
  bindings. Library output messages now have fixed log levels, so
  `--log-as-error library` no longer stops generation. If the generated
  files differ from the plan, hs-bindgen reports a notice.
  See [issue #2420][is-2420] and [issue #2421][is-2421].

[is-2420]: https://github.com/well-typed/hs-bindgen/issues/2420
[is-2421]: https://github.com/well-typed/hs-bindgen/issues/2421

* A macro definition that cannot be read into name, parameters and
  replacement list is now reported as such ("Could not read macro
  definition"), apart from macros the macro language cannot parse.

* Messages about binding specifications are now located at the declaration
  they are about, like the messages of name mangling and selection, and
  sorted by that location.

* Messages without a location (e.g. "No declarations matched the selection
  predicate", or the summaries of dropped macros) now come first.

* The Info-level messages of name mangling about assigned names ("Assigned
  name", "Reused assigned name") are now reported only for selected
  declarations; their trace IDs gain the prefix `select-` (e.g.,
  `select-mangle-names-assigned-name`). See [issue #1554][is-1554].

[is-1554]: https://github.com/well-typed/hs-bindgen/issues/1554

* A selected declaration that uses an unusable or unselected declaration no
  longer also reports that the Haskell name of that declaration is not
  mangled ("Underlying type constructor not mangled"); the message on its
  missing transitive dependencies already reports the declaration.

* We now also store if a declaration is deprecated, even when we do not
  generate a binding for the declaration. This affects squashed typedefs, and
  declarations that fail to parse or are unusable. The `DeclDeprecated`
  selection predicate matches them, and selecting a deprecated squashed typedef
  reports "Selected a deprecated declaration". Previously, there was no
  deprecation warning.

* When there are no declarations to bind, the notice now reads `No module for
  "M": there are no declarations to bind`, or with `--single-file`, `Module "M"
  is empty: there are no declarations to bind`. Previously it said "No output
  generated", even when a binding specification was written.

* Doxygen now reads every header that holds a declaration the selection
  predicate selects. Previously, it read only the main headers, so with
  `--select-from-main-header-dirs`, for example, the selected declarations of
  included headers had no Doxygen comments. Program slicing adds no headers,
  so Doxygen still ignores the comments of a header whose declarations only
  slicing selects.

* We now emit a warning when a prescriptive binding specification specifies a
  representation that does not match the kind of declaration, or if the list of
  fields in a record representation specification does not match the number of
  fields in the declaration.

* A "not implemented" warning is emitted if the `typealias` representation is
  specified in a prescriptive binding specification.

* Record/`newtype` constructor and field names specified via a prescriptive
  binding specification are now used.

* When a type is given an `emptydata` representation in a prescriptive binding
  specification, the `StaticSize` instance may be omitted.

* A warning is emitted if a prescriptive binding specification specifies a
  type class or strategy that is not supported for declaration kind.

* A "not implemented" warning is emitted if a prescriptive binding specification
  configures squashing that is not done by default.

* A "not implemented" warning is emitted if a prescriptive binding specification
  requires an instance that is not generated, omits an instance that is
  generated, or specifies a strategy that is not used to generate the instance.

* A "not implemented" warning is emitted if a prescriptive binding specification
  specifies instance constraints.

### Bug fixes

* The `StaticSize` instance of a `typedef` with the `emptydata` representation
  now has the alignment of the `typedef`, which an attribute can change (e.g.,
  `typedef struct S T __attribute__((aligned(16)));`). Previously, it had the
  alignment of the underlying type.

* The Haskell type of a `struct`, `union` or `enum` into which `hs-bindgen`
  squashes a `typedef` now has at least the alignment of the `typedef`, which an
  attribute can raise (e.g.,
  `typedef struct { int a; } T __attribute__((aligned(16)));`). Previously, it
  had the alignment of the `struct`, `union` or `enum`, so that code allocating
  a `T` from Haskell could violate the alignment that C assumes. This affects,
  for example, `__pthread_unwind_buf_t` of glibc. The `Prim` instance of an
  `enum` is an exception: it still has the alignment of the underlying type. See
  [issue #2461][is-2461].

[is-2461]: https://github.com/well-typed/hs-bindgen/issues/2461

* An untagged `enum` whose underlying type is a `typedef` (C23, e.g.,
  `enum : uint8_t { A, B };`) no longer panics ("Expected TypePrim"). Its
  constants are pattern synonyms of the `typedef`'s Haskell type, and they
  depend on the `typedef` for selection. See [issue #2387][is-2387].

[is-2387]: https://github.com/well-typed/hs-bindgen/issues/2387

* A `struct` with a flexible array member that is used by value, e.g., by a
  `typedef` or a `const` global, no longer panics ("Type not found"). Its
  users see the type synonym for `WithFlam`, which has no instances. See
  [issue #2404][is-2404].

[is-2404]: https://github.com/well-typed/hs-bindgen/issues/2404

* An `enum` whose fixed underlying type comes from an external binding
  specification (C23, e.g., `enum E : T { A };`) now gets only the instances
  that `T` supports. Most instances need the same instance of `T` (e.g., `Eq`,
  `Bitfield`, `HasFFIType` or `Prim`), and `Storable` needs `ReadRaw` and
  `WriteRaw`. The pattern synonyms of the constants need `Eq` and `Num`, and
  the `CEnum` and `SequentialCEnum` instances need `Integral`, `Read` and
  `Show` as well. If these are missing, `hs-bindgen` generates no `CEnum`
  instance, and perhaps no pattern synonyms, with a warning ("The underlying
  type of the enum has no ..."); `Show` then shows, and `Read` reads, the
  constructor applied to the value (e.g., `E 1`), as `CEnum` does for an
  undeclared value. The constants of an untagged `enum` (e.g.,
  `enum : T { A };`) whose underlying type lacks `Eq` or `Num` are not
  generated, with a warning. Previously, the generated code did not compile.
  See [issue #2434][is-2434].

[is-2434]: https://github.com/well-typed/hs-bindgen/issues/2434

* A bit-field whose Haskell type lacks a `Bitfield` instance no longer yields
  code that does not compile. A `struct` with such a bit-field gets no
  `ReadRaw`, `WriteRaw`, `Storable` and `IsStruct` instances, and so neither
  do its users by value; a `union` gets no `HasField` and `HasFieldCompat`
  instances for such a bit-field. Both come with a warning ("The type of field
  ... has no Bitfield instance"). Without a binding specification of your own,
  this happens for bit-fields of type `time_t`, `clock_t`, `wctype_t` or
  `wctrans_t`, which the standard library binding specification maps to types
  without `Bitfield`. The value accessors of a `union` field that goes via an
  anonymous `struct` or `union` now need those of the anonymous member, and a
  `union` bit-field needs `Bitfield` of its type instead of `Storable`. A
  `union` field whose type lacks `Storable`, and so gets no value accessors,
  now comes with a warning as well ("The type of field ... has no Storable
  instance"). See issues [#1621][is-1621] and [#2253][is-2253].

[is-1621]: https://github.com/well-typed/hs-bindgen/issues/1621
[is-2253]: https://github.com/well-typed/hs-bindgen/issues/2253

* A bit-field of an anonymous `struct` or `union` member, accessed from the
  enclosing type (e.g., `y` in `struct S { struct { char y : 3; }; };`), now
  gets a `HasCBitfield` instance, and the `HasField` instance on a pointer to
  the enclosing type returns a `BitfieldPtr`. Previously, it got a `HasCField`
  instance instead, and the pointer referred to a whole value of the type of
  the bit-field, so that reading and writing through it accessed the wrong
  bits.

* A tagged `enum` now depends on the `typedef` that fixes its underlying type
  (C23, e.g., `enum E : T { A };`). Previously, if `T` was not selected,
  `hs-bindgen` panicked ("Type not found"); now `E` is deselected with a
  warning, unless program slicing selects `T`.

* A `struct` or `union` defined inline in a variable or function declaration
  that fails to parse (e.g., `struct s { long double x; } v;`) is now
  reported with its parse failure. Previously, it was reported as conflicting
  with itself. See [issue #2308][is-2308].

[is-2308]: https://github.com/well-typed/hs-bindgen/issues/2308

* An `extern` variable or a function that defines a tagged `struct` or `union`
  with an unnamed `struct` or `union` nested in it (e.g.,
  `extern struct s { struct { int a; } in; } v;`) is now bound. Previously, it
  was dropped with an `Unexpected unnamed declaration` warning, which is meant
  for variables and functions whose own type is unnamed. See [issue
  #2310][is-2310].

[is-2310]: https://github.com/well-typed/hs-bindgen/issues/2310

* Improve trace messages: If a `struct` or `union` fails to parse because a
  nested declaration fails to parse; the nested declaration which failed to
  parse is now reported. In particular, the failure of an unnamed nested
  declaration (e.g., `struct s { struct { long double x; } m; };`) is no longer
  lost. See [issue #1851][is-1851].

[is-1851]: https://github.com/well-typed/hs-bindgen/issues/1851

* A macro dropped because it fails to typecheck no longer gets a spurious
  warning that its transitive dependencies are missing: it no longer depends
  on the declarations its body refers to.
* Ignore attributes that `libclang` does not expose, such as `availability`,
  `swift_private` and `weak`, when parsing global variable declarations.
  Previously, such a variable was dropped with a `Conflicting declarations`
  warning. See [issue #2304][is-2304].
* Ignore the `objc_boxable` attribute when parsing struct and union
  declarations. Previously, the declaration was dropped with a `Failed to
  parse a declaration because some of its nested declarations failed to parse`
  warning. See [issue #2302][is-2302].
* Ignore the `flag_enum` attribute, and attributes that `libclang` does not
  expose such as `enum_extensibility`, when parsing enum declarations.
  Previously, these triggered a `Bug`-level `Unexpected cursor kind` trace.
  See [issue #2303][is-2303].

[is-2302]: https://github.com/well-typed/hs-bindgen/issues/2302
[is-2303]: https://github.com/well-typed/hs-bindgen/issues/2303
[is-2304]: https://github.com/well-typed/hs-bindgen/issues/2304

* Bug-level delayed messages are now reported for every declaration, as
  intended: also for conflicting, external, squashed and unusable ones.

* A selected declaration that is unusable (e.g., because name mangling fails)
  now also reports its earlier delayed messages, such as parse warnings.
  Previously, they were lost.

* A macro that references a later-defined type-macro by pointer (e.g.,
  `#define P T *` before `#define T int`) now typechecks. Previously, it failed
  with "Unbound variable".

* A declaration that is declared more than once (e.g., the tentative
  definitions `int i; int i;`) now reports each of its parse messages once.
  Previously, it reported a message once per declaration carrying it. See
  [issue #2099][is-2099].

[is-2099]: https://github.com/well-typed/hs-bindgen/issues/2099

- Due to internal naming clashes, a field whose type uses a macro could
  accidentally be assigned the type of a different field that uses a macro.
  This is no longer the case. See [issue #2345][is-2345].

[is-2345]: https://github.com/well-typed/hs-bindgen/issues/2345

* A function with an argument or result that has no FFI type is now dropped with
  a warning ("... has no FFI type ..."). Previously, `hs-bindgen` panicked.
  * A nested function type (e.g., the argument of `void g(V (*x)(void));`, with
    `typedef void V;`) or a function typedef (e.g., `typedef V F(void);`) with
    such an argument or result now does not get `ToFunPtr` and `FromFunPtr`
    instances, with a warning. Previously, `hs-bindgen` panicked.
  * A function type that passes a struct, union or complex value (e.g., the
    argument of `void h(struct S (*x)(void));`) still does not get these
    instances, but now `hs-bindgen` informs the user with an info message.
  * Each distinct function type is reported once, and only if it would
    otherwise get these instances: it is the type of a function typedef, or
    one of its types is defined in the module.

* Function types that differ only in qualifiers (e.g., `void (*)(const T)` and
  `void (*)(T)`) no longer generate duplicate `ToFunPtr` and `FromFunPtr`
  instances. See [issue #2364][is-2364].

[is-2364]: https://github.com/well-typed/hs-bindgen/issues/2364

* A nested function type with an array argument (e.g., the argument of
  `void a(void (*x)(T y[3]));`) now gets `ToFunPtr` and `FromFunPtr`
  instances for `Ptr T -> IO ()`. Previously, the instance head applied the
  type family `Elem`, which GHC rejects. Function types that differ only in
  the size of an array argument, or in an array argument and the
  corresponding pointer argument, share one pair of instances. A nested
  function type with an array typedef argument (e.g., `void (*)(A y)`, with
  `typedef T A[3];`) does not get these instances, with a warning. See [issue
  #2365][is-2365].

[is-2365]: https://github.com/well-typed/hs-bindgen/issues/2365

* A nested function type whose only type defined in the module is a squashed
  typedef (e.g., the argument of `void h(void (*x)(T *));`, with
  `typedef struct S T;`) now gets `ToFunPtr` and `FromFunPtr` instances.
  Previously, they were missing.

* An FFI type is now properly derived for a macro type that references other
  types. Previously, we would fail to do this, which would cause missing FFI
  types in generated external binding specifications. See [issue
  #2357][is-2357].

[is-2357]: https://github.com/well-typed/hs-bindgen/issues/2357

* A generated binding specification now only lists an FFI type if it also lists
  a `HasFFIType` instance and vice versa. See [issue #2354][is-2354].

[is-2354]: https://github.com/well-typed/hs-bindgen/issues/2354

* Every `enum` now derives `Bitfield` by `newtype` deriving, and generated
  binding specifications list it. The code generated for a bit-field of `enum`
  type now compiles. See [issue #2403][is-2403].

[is-2403]: https://github.com/well-typed/hs-bindgen/issues/2403

* Source files are now assumed to be UTF-8 encoded, which is required by
  `libclang`, ignoring any system locale configuration. See
  [issue #2341][is-2341].

[is-2341]: https://github.com/well-typed/hs-bindgen/issues/2341

- Recognize `typedef`s of `void` even if they include elaborate type sugar
  and/or qualifiers. Such `typedef`s would previously induce a panic. See [issue
  #2359][is-2359].

- Drop global variables of a `void` type with a warning message. Such variables
  would previously induce a panic. See [issue #2359][is-2359].

[is-2359]: https://github.com/well-typed/hs-bindgen/issues/2359

* Macros that are `#undef`'ed at some point in a translation unit are now
  recognized, and no bindings will be generated for such macros. See [issue
  #1956][is-1956] and [issue #2048][is-2048].

[is-1956]: https://github.com/well-typed/hs-bindgen/issues/1956
[is-2048]: https://github.com/well-typed/hs-bindgen/issues/2048

### Binding specification format

* Upgrade the version of generated binding specifications to `2.0`. Binding
  specifications with version `1.0` can still be parsed. See [issue
  #2355][is-2355].

* Add associated type synonyms to type class instances. They are currently only
  used by `HasFFIType` instances in external binding specifications. In other
  cases, they are ignored. See [issue #2355][is-2355].

  For example, if a class `C` has an associated type `A`, then an instance for
  type `T` may list an associated type as follows:

  ```yaml
  hstypes:
  - hsname: T
    instances:
    - class: C
      associated:
      - type: A
        hsmodule: SomeModule
        hsname: SomeType
  ```

* The `ffitype` field of the `newtype` representation is now instead an
  associated type of the `HasFFIType` class instance. See [issue
  #2355][is-2355].

  For example, the following:

  ```yaml
  hstypes:
  - hsname: T
    representation:
      newtype:
        ffitype:
          hsmodule: M
          hsname: F
    instances:
    - HasFFIType
  ```

  Is now specified as:

  ```yaml
  hstypes:
  - hsname: T
    instances:
    - class: HasFFIType
      associated:
      - type: FFIType
        hsmodule: M
        hsname: F
  ```

[is-2355]: https://github.com/well-typed/hs-bindgen/issues/2355

## 1.0.0.0 -- 2026-10-08

### Breaking changes

* Drop support for GHC 9.2.
* Bindings generated by earlier versions do not compile against the new
  `hs-bindgen-runtime`; regenerate them. See the `hs-bindgen-runtime`
  changelog.
* Macros defined on the command line are no longer passed to Clang as `-D`
  arguments but are *root directives*: an ordered list of `#include` and
  `#define` directives. The root header is rendered from this list, and the
  generated C wrapper source starts with the same rendering, so that binding
  generation and binding compilation agree by construction. The wrapper
  translation unit of a module therefore includes every main header.
  Previously, `-D FOO` had to be stated twice: once for `hs-bindgen` and once
  as `ghc-options: -optc-DFOO` in the `.cabal` file. See [issue
  #2214][is-2214] and the [C stages][manual-c-stages] manual page.
  * The CLI option `-D`/`--define-macro` is replaced by `--hash-define NAME
    VALUE`. The order of `--hash-define` and `HEADER` arguments matters.
    `--hash-define` takes *two* arguments: `-DFOO` becomes `--hash-define FOO
    1`; an empty replacement list is `--hash-define FOO ''`.
  * `ClangArgsConfig.defineMacros` is removed. In Template Haskell mode, use
    the new `hashDefine :: String -> String -> BindgenM ()` next to
    `hashInclude`. This is `#define` syntax, not `-D` syntax: `hashDefine
    "FOO" ""` is `#define FOO`, `hashDefine "FOO" "1"` is `#define FOO 1`.
  * As before, raw `-D` options passed via `argsBefore`/`argsInner`/`argsAfter`
    or `BINDGEN_EXTRA_CLANG_ARGS` reach binding generation only, not the
    compilation of the C wrapper.
* Macros defined by `-D` Clang options or by `#define` root directives are now
  declarations. See [issue #2280][is-2280].
  * They are not in any header, so the default selection predicate does not
    select them; program slicing selects the ones a selected declaration uses.
  * Consider `struct S { T x; };` with `-DT=int`. Previously, `x` was a
    `CInt`. Now, `S` is deselected without program slicing, just as if `T`
    were defined in a header that is not a main header; with program slicing,
    `x` has the macro type `T`.
  * `--select-all` selects all of these macros, including those the Clang
    driver defines itself, such as `__GCC_HAVE_DWARF2_CFI_ASM`. So does
    `--select-by-decl-name` when its pattern matches their names. See also the
    new selection predicate `--select-from-all-headers`.
  * Generated binding specifications do not list these macros.
* The `IncludeDir` data constructors have been renamed: `Dir` → `AbsDir` and
  `Pkg` → `PkgDir`. Their paths are now checked in Template Haskell mode: a
  relative `AbsDir` path warns (it is resolved against the working directory of
  the compiler invocation), and an absolute `PkgDir` path is an error (the
  package root would be discarded). See [issue #2217][is-2217].
* The `SelectPredicate` type has been renamed to `SelectionPredicate`, and the
  `selectPredicate` field of `Config_` has been renamed to
  `selectionPredicate`.
* The `--select-by-header-path` regex now matches against canonical absolute
  paths. See [issue #2236][is-2236].
* The `--path-style` CLI option and the corresponding `PathStyle` type and
  `haddockPathStyle` field of `Config_` have been removed. They had no effect:
  generated Haddock comments show the header path as written in the `#include`
  directive. See [issue #2266][is-2266].
* The `--log-show-time` CLI option has been removed. Trace output no longer
  includes timestamps.
* CLI exit codes have changed. Exit code 2 is now used for CLI usage errors;
  a failed call to `libclang` now exits with code 3 (previously 2), and an
  error in `hs-bindgen` with code 4 (previously 3). See the invocation section
  of the manual.
* The `LLVM_CONFIG` environment variable is no longer used to locate
  `llvm-config`. Set `LLVM_PATH`, or configure `PATH` so that the desired
  `llvm-config` is found.
* Generated field names referencing anonymous structs and unions are now
  prefixed with `anon'`. This highlights that the field is generated by
  `hs-bindgen`; the tick ensures that the name cannot clash with a C field,
  since ticks are not allowed in C identifiers. Since anonymous structs and
  unions are named after the generated fields, these names now also include an
  `anon'` infix. Code rarely needs to refer to these names: the fields of an
  anonymous struct or union can be accessed as indirect fields of the
  enclosing struct or union (see below). See [issue #2064][is-2064] and [PR
  #2070][pr-2070].
* Tagged types that would clash with the name of a typedef that refers to them
  are now disambiguated with a `_struct`/`_union`/`_enum` suffix (mirroring the
  C keyword) instead of `_Aux`. Clash detection now also looks through arrays,
  blocks, and function types (argument and result types), not just pointers,
  so e.g. `typedef struct {…} foo[10];` no longer produces clashing names.
  Qualifiers (e.g. `const`) are treated as transparent, so `typedef const
  struct {…} foo;` is now squashed like its unqualified counterpart. This
  renames affected generated identifiers. See [issue #1445][is-1445].
* Derived names (data constructors, record fields, union getters and setters,
  enum constants, and `_Aux` types for flexible array members and function
  pointers) are now checked for collisions. A declaration whose derived names
  collide is deselected with a warning instead of producing uncompilable
  Haskell. In particular, under `OmitFieldPrefixes`, a struct with two fields
  that mangle to the same Haskell name is deselected. See [issue
  #1432][is-1432].
* Modules generated under `OmitFieldPrefixes` now enable `NoFieldSelectors` (in
  addition to `DuplicateRecordFields`). No top-level field selector is emitted,
  so an unprefixed field name can no longer clash with a non-field declaration
  of the same name; fields are accessed via `HasField`/record dot syntax.
* Remove the generated union getters and setters (e.g. `get_u_c`). Use the new
  `get` and `set` functions from `hs-bindgen-runtime` instead. See [issue
  #2060][is-2060] and [PR #2091][pr-2091].
* Character literal macros are now translated to `CChar` (previously
  `CharValue` from `c-expr-runtime`), and string literal macros to a strict
  `ByteString` (previously `(Ptr CChar, Int)`). Multi-character literal macros
  (e.g. `#define X 'ab'`) are no longer supported, as their value is
  implementation-defined.
* The types used in `foreign import` declarations (FFI types) have been
  overhauled. Previously, every argument and result type was reduced to a
  primitive type with a fixed size, which made the generated bindings less
  portable than necessary. See the [FFI types][manual-ffi-types] manual page
  and [PR #2267][pr-2267].
  * An external binding specification can (and should) specify the FFI type of
    a Haskell type: a module and a type that may appear in a `foreign import`
    when that module is in scope. Generated `foreign import`s use the FFI type,
    and convert from and to the Haskell type with `toFFIType`/`fromFFIType` of
    the `HasFFIType` class.
  * `HasFFIType` instances are now only generated for types that can be used in
    `foreign import` argument and result positions.
  * `HasFFIType` is an open class: users can write instances, e.g. for types
    referenced by external binding specifications.
* In external binding specifications, the class name `HasField` now records
  that a type has the usual `HasField` instances for the fields of record
  datatypes. Specifications that use `HasField` for the `HasField` instances of
  the pointer manipulation API must rename it to `HasFieldPtr`. See [PR
  #2094][pr-2094].
* The name mangler reserves the names that generated modules import
  unqualified from the `Prelude`, each in its namespace. See [issue
  #2287][is-2287].
  * `String` and `fmap` are now reserved: a C type `string` becomes `String'`,
    a C function `fmap` becomes `fmap'`.
  * `Void`, `FiniteBits` and `showsPrec` are no longer reserved: a C type
    `Void` becomes `Void`, not `Void'`.
  * Reserved names apply only in their own namespace: a C enumeration constant
    `Eq` becomes the pattern `Eq`, not `Eq'`. The names of `Foreign.C.Types`,
    such as `CInt`, remain reserved for types and constructors alike.

### New features

* Macro handling has been overhauled. See [PR #1862][pr-1862].
  * Type-like macros (e.g. `#define A int`) are now parsed and typechecked
    together with value-like macros (e.g. `#define FOO 1`) using `c-expr-dsl`,
    rather than `language-c`, and translated directly to Haskell types. See
    [issue #1953][is-1953].
  * Names in macro bodies are resolved against all declarations in the
    translation unit.
  * Program slicing follows the dependencies of macros: selecting a macro also
    selects the declarations it uses.
  * When reparsing a declaration that uses macros, only the macros Clang
    expanded *in that declaration* are substituted.
  * Macro expansions in global variable declarations are supported. See [issue
    #831][is-831].
* Declarations may use type macros together with other macros, including
  macros that `hs-bindgen` cannot translate, such as macros expanding to
  attributes. The type macros are reflected in the generated bindings, and the
  other macros are expanded as Clang expands them. Previously, type macros were
  only supported in bindings that used no other macros at all.
  Support is decided per declaration: it works as long as no macro the
  declaration expands is ambiguous, that is, neither the macro nor any macro it
  depends on has conflicting redefinitions (see below). See [issue
  #1225][is-1225], [issue #2012][is-2012], [PR #1892][pr-1892] and [PR
  #2034][pr-2034].
* Benign macro redefinitions now collapse into one declaration, and do not
  make the expansion of the macro ambiguous. A macro redefinition is benign if
  and only if all definitions have the same name, parameter list and
  replacement list (white space within the replacement list is ignored), and
  none of the macros they depend on, directly or indirectly, has conflicting
  redefinitions; all other redefinitions conflict. In particular, repeating a
  definition word for word conflicts if a macro it uses is redefined
  differently in between. We generate no bindings for a macro with conflicting
  redefinitions. For any repeated
  declaration, macro or not, we keep the definition in a main header, or the
  first if none is in a main header. A declaration first defined in an
  included header and repeated in a main header is therefore now selected by
  the default selection predicate. See [issue #2264][is-2264] and [PR
  #2281][pr-2281].
* In Template Haskell mode, the macro language (how macro bodies are parsed,
  typechecked and translated) can be chosen:
  `HsBindgen.TH.withHsBindgenMacroLang` takes the macro language as an
  argument, while `withHsBindgen` uses the default. `HsBindgen.Macro` provides
  `cExpr` (the default), `empty` (recognises no macros; Clang's own expansions
  are used), and `raw` (every macro becomes a `HsBindgen.Runtime.Macro.Raw
  String` value holding its name, parameter list and token spellings).
  The macro language argument is a function of the C standard, which
  `withHsBindgenMacroLang` detects. The macro language interface is opaque, so
  custom macro languages are not yet supported; they will be once the
  `hs-bindgen` library API is finalised (see [issue #1003][is-1003]). See
  [issue #2242][is-2242] and [issue #2243][is-2243].
* A new CLI option `--parse-empty-macros` (`EmptyMacros` with
  `ParseEmptyMacros`/`DoNotParseEmptyMacros` in Template Haskell mode) passes
  macros with an empty replacement list on to the macro language. `raw` can
  translate such macros. The default `cExpr` has no expression to translate and
  declines them; they are reported like any other macro that failed to
  translate. By default, empty macros are not parsed at all, since include
  guards have this shape. See [issue #2246][is-2246].
* `hs-bindgen` now emits a single, default-visible summary line reporting how
  many selected macros it failed to translate, e.g. `14 macros failed to
  translate; use --log-enable-macro-warnings for details`. Previously these
  failures were only logged at `Info` level and hidden at the default
  verbosity, giving the impression that macros were not translated at all. See
  [issue #2185][is-2185].
* A new CLI option `--select-from-all-headers` (`SelectHeader FromAllHeaders`
  in Template Haskell mode) selects every declaration in any header, main or
  included. Unlike `--select-all`, it does not select macros defined by `-D`
  Clang options or by root directives. See [issue #2280][is-2280].
* Extract Haddock documentation from C headers using Doxygen. When the
  `doxygen` binary is available on `PATH`, `hs-bindgen` invokes it to parse
  structured documentation comments (Javadoc/Doxygen-style `/** ... */`) and
  translates them into Haddock comments on the generated bindings. If `doxygen`
  is not found, `hs-bindgen` warns and generates metadata-only comments (source
  location and C name).
* Mirror Doxygen `@defgroup` sections (including nested `@ingroup` groupings)
  as Haddock section headers in the export lists of generated modules.
* The `hs-bindgen-cli info doxygen` subcommand dumps the parsed Doxygen
  comments.
* Generate class instances for field access and zero values of structs,
  unions and newtypes:
  * `GHC.Records.Compat.HasField` instances for struct fields, union fields,
    and the fields of generated newtypes (for typedefs, enums, and macro
    types), with Haddock comments;
  * `GHC.Records.HasField` instances for union fields;
  * `HsBindgen.Runtime.Struct.IsStruct` instances for structs;
  * `HsBindgen.Runtime.Union.IsUnion` instances for unions.

  With `OverloadedRecordUpdate` (see `HsBindgen.Runtime.Overloading`), struct
  and union values can be constructed by record updates of the zero value of
  `IsStruct` or `IsUnion`. This is particularly useful for unions, which are
  opaque datatypes, and combines with indirect fields (see below).

  See [issue #2059][is-2059], [issue #2060][is-2060], [issue #2083][is-2083],
  [issue #2121][is-2121], [PR #2075][pr-2075], [PR #2087][pr-2087], [PR
  #2091][pr-2091], [PR #2150][pr-2150] and [PR #2164][pr-2164].
* Generate `HasField` instances for indirect fields, both for values and, for
  the pointer manipulation API, for pointers. Indirect fields are fields of
  anonymous structs and unions that can be accessed as if they were fields of
  the enclosing struct or union, as in C. With `OverloadedRecordDot`, a field
  of an anonymous union inside a struct can thus be read from a value of, or a
  pointer to, the struct directly, without naming the generated union type.
  See [issue #2061][is-2061] and [PR #2136][pr-2136].
* Support bit-fields in unions. See [issue #1253][is-1253].
* Generate `_Aux` newtypes for function types that are indirectly referenced by
  `typedef`s. Previously these newtypes were only generated when function types
  were indirectly referenced through pointers. Now any type of indirection is
  supported, such as arrays, qualifiers, and blocks. Likewise, generate
  `ToFunPtr` and `FromFunPtr` instances for all nested function types,
  including those nested in global variables and typedefs. See [issue
  #1520][is-1520] and [PR #2068][pr-2068].
* Generate a `StaticSize` instance for `emptydata` types whose underlying C
  type is complete (a struct, union, or enum with a known size and alignment,
  or a typedef of one), so that callers can allocate the type from Haskell even
  though its fields are hidden. Types that are opaque in C (such as forward
  declarations) get no instance. See [issue #2014][is-2014].
* The C type specification of binding specifications gains an `enum` key with
  values `open` (default) or `closed`. For a closed `enum`, we generate a
  `COMPLETE` pragma for the declared patterns, so that GHC considers a match
  on all of them exhaustive. See [issue #2101][is-2101].
* In Template Haskell mode, external types referenced via external binding
  specifications that are not in scope now produce a helpful compile error
  suggesting the missing import.
* A new CLI option `--color WHEN` controls ANSI colours in diagnostics, where
  `WHEN` is `always`, `auto` (default: detect terminal support), or `never`.
  See [issue #2166][is-2166].
* A new CLI option `--log-squashed-as-info` (and matching
  `CustomLogLevelSetting` constructor `MakeMangleNamesSquashedInfo`) demotes
  the `select-mangle-names-squashed` trace from `Notice` to `Info`, so the
  per-typedef squash messages no longer appear at the default verbosity. See
  [issue #1574][is-1574].
* A new CLI option `--log-as-error-bugs` turns bug-level trace messages into
  errors. This is useful when `hs-bindgen` is used in a CI pipeline.
* The `hs-bindgen-cli info include-graph` command gained a `--toposort` flag
  that outputs the headers as a topologically sorted list (one per line, each
  header after the ones it `#include`s) instead of a Mermaid graph. Respects
  `--include`/`--exclude` and `--show-paths`. See [issue #2080][is-2080].
* Support LLVM/Clang 23. See [issue #2235][is-2235].

### Minor changes

* The `c-expr-dsl` and `c-expr-runtime` libraries have been extracted into
  their own repository ([well-typed/c-expr](https://github.com/well-typed/c-expr))
  and are consumed from Hackage.
* Print types without redundant parentheses, and type operators with infix
  notation, in generated bindings. See [issue #1790][is-1790], [issue
  #1715][is-1715] and [PR #1917][pr-1917].
* `HsBindgen.TH` now also exports `BindgenM` (opaque).
* `hs-bindgen-cli info builtin-macros` no longer lists macros defined by `-D`
  Clang options, including the ones the Clang driver adds itself. See [issue
  #2280][is-2280].
* Trace messages capture call stacks where they are created rather than where
  they are emitted, making `--log-show-call-stack` output point at the code
  that produced the message.

### Bug fixes

* Generated modules no longer clash with `Prelude` names. Previously, C
  declarations such as `typedef int Maybe` or `enum { LT, EQ, GT }` resulted in
  ambiguous names. See [issue #2287][is-2287].
* Object-like macros whose replacement list starts with `(`, such as
  `#define G (x, y) x + y`, are no longer parsed as function-like macros. A
  macro is function-like only if there is no white space between its name and
  the opening parenthesis.
* A function-like macro whose parameter is spelled like a C keyword, such as
  `#define F(bool) bool`, is no longer dropped. Such a parameter shadows the
  keyword in the replacement list: the body of `#define F(bool) bool` is the
  parameter, not the type.
* A header that uses a macro defined by a `-D` Clang option, and then redefines
  it, no longer makes `hs-bindgen` panic. The redefinition is now a conflict,
  like two differing definitions in a header. See [issue #2280][is-2280].
* Fix the parsing of primitive types in declarations that involve macro
  expansions. The bug would, for example, cause `long long int` to be parsed as
  `long int` in some cases. See [issue #1685][is-1685] and [PR #1921][pr-1921].
* Fix the reparser to ignore storage class specifiers, function specifiers, and
  attribute specifier sequences. Previously, macro-using declarations carrying
  any of these failed to reparse and silently fell back to the un-reparsed
  type, dropping macro typedef names from generated bindings. See [issue
  #1891][is-1891] and [PR #1955][pr-1955].
* Prevent confusing info-level messages for reparse errors involving
  declarations that contain nested declarations. For example, for a nested
  declaration such as `typedef struct { MyInt x; } * foo;` where `MyInt` is a
  macro type, a message would be traced that `foo` could not be reparsed, even
  though the struct field `x` is still reparsed successfully. See [issue
  #1382][is-1382] and [PR #2021][pr-2021].
* Unnamed declarations originating from the same macro expansion no longer
  make `hs-bindgen` panic. Their identifiers now include a hash of the
  declaration, which makes them unique on all supported LLVM versions. See
  [issue #1860][is-1860] and [issue #2210][is-2210].
* Support untagged structs, unions and enums that are indirectly referenced
  by global variables. For example, `struct { int x; } var;` was
  previously supported but `struct { int x; } * var;` or `struct { int x; }
  var[];` would cause a panic. See [PR #2017][pr-2017].
* External binding specifications now match correctly when the same header is
  reached by different `#include` spellings (e.g. `../core.h` vs `core.h`).
  Identity comparisons use canonical paths instead of the Clang-reported
  filename, which depends on include order. See [issue #2236][is-2236].
* Declarations using `_Float16`, `__fp16`, `__bf16`, or `__ibm128` now fail to
  parse with an unsupported-feature warning, instead of being reported as a
  bug in `hs-bindgen`. See [issue #2230][is-2230].
* Declarations using SIMD vector types now fail to parse with an
  unsupported-feature warning. See [issue #2198][is-2198].
* Declarations with unexposed types (such as the type of `malloc` with
  LLVM/Clang 22) now fail to parse with a warning.
* Silently ignore `__declspec(dllimport)` and `__declspec(dllexport)`
  attributes when parsing function, variable, and enum declarations.
  Previously, these triggered a `Bug`-level `Unexpected cursor kind` trace on
  Windows for every CRT declaration carrying `__declspec(dllimport)`. See
  [issue #1910][is-1910].
* `_Static_assert` declarations are now ignored, rather than reported as an
  unexpected cursor kind.
* Generated modules now enable every language extension they need, such as
  `FlexibleInstances` and `ForeignFunctionInterface`, so that they compile
  with `Haskell2010` or `Haskell98` as the default language. Previously, some
  of these were covered only implicitly by `GHC2021`.
* Stop emitting the `CApiFFI` language pragma in generated modules that do not
  use the `capi` calling convention. See [issue #1868][is-1868].
* Fix reversed order of Haddock documentation in Template Haskell mode. See
  [issue #1832][is-1832] and [PR #1895][pr-1895].
* In Template Haskell mode, traces are no longer prefixed with "Template
  Haskell error: ", which made warnings look like errors. All traces now go to
  `stderr` (previously, only warnings and errors did). See [issue
  #2216][is-2216].
* Fix duplicated `--safe`, `--unsafe`, and `--pointer` options in the
  `preprocess --help` output. See [issue #2010][is-2010].

[manual-c-stages]: https://github.com/well-typed/hs-bindgen/blob/main/manual/low-level/usage/c-stages.md
[manual-ffi-types]: https://github.com/well-typed/hs-bindgen/blob/main/manual/low-level/translation/ffi-types.md
[is-831]: https://github.com/well-typed/hs-bindgen/issues/831
[is-1003]: https://github.com/well-typed/hs-bindgen/issues/1003
[is-1225]: https://github.com/well-typed/hs-bindgen/issues/1225
[is-1253]: https://github.com/well-typed/hs-bindgen/issues/1253
[is-1382]: https://github.com/well-typed/hs-bindgen/issues/1382
[is-1432]: https://github.com/well-typed/hs-bindgen/issues/1432
[is-1445]: https://github.com/well-typed/hs-bindgen/issues/1445
[is-1520]: https://github.com/well-typed/hs-bindgen/issues/1520
[is-1574]: https://github.com/well-typed/hs-bindgen/issues/1574
[is-1685]: https://github.com/well-typed/hs-bindgen/issues/1685
[is-1715]: https://github.com/well-typed/hs-bindgen/issues/1715
[is-1790]: https://github.com/well-typed/hs-bindgen/issues/1790
[is-1832]: https://github.com/well-typed/hs-bindgen/issues/1832
[is-1860]: https://github.com/well-typed/hs-bindgen/issues/1860
[is-1868]: https://github.com/well-typed/hs-bindgen/issues/1868
[is-1891]: https://github.com/well-typed/hs-bindgen/issues/1891
[is-1910]: https://github.com/well-typed/hs-bindgen/issues/1910
[is-1953]: https://github.com/well-typed/hs-bindgen/issues/1953
[is-2010]: https://github.com/well-typed/hs-bindgen/issues/2010
[is-2012]: https://github.com/well-typed/hs-bindgen/issues/2012
[is-2014]: https://github.com/well-typed/hs-bindgen/issues/2014
[is-2059]: https://github.com/well-typed/hs-bindgen/issues/2059
[is-2060]: https://github.com/well-typed/hs-bindgen/issues/2060
[is-2061]: https://github.com/well-typed/hs-bindgen/issues/2061
[is-2064]: https://github.com/well-typed/hs-bindgen/issues/2064
[is-2080]: https://github.com/well-typed/hs-bindgen/issues/2080
[is-2083]: https://github.com/well-typed/hs-bindgen/issues/2083
[is-2101]: https://github.com/well-typed/hs-bindgen/issues/2101
[is-2121]: https://github.com/well-typed/hs-bindgen/issues/2121
[is-2166]: https://github.com/well-typed/hs-bindgen/issues/2166
[is-2185]: https://github.com/well-typed/hs-bindgen/issues/2185
[is-2198]: https://github.com/well-typed/hs-bindgen/issues/2198
[is-2210]: https://github.com/well-typed/hs-bindgen/issues/2210
[is-2214]: https://github.com/well-typed/hs-bindgen/issues/2214
[is-2216]: https://github.com/well-typed/hs-bindgen/issues/2216
[is-2217]: https://github.com/well-typed/hs-bindgen/issues/2217
[is-2230]: https://github.com/well-typed/hs-bindgen/issues/2230
[is-2235]: https://github.com/well-typed/hs-bindgen/issues/2235
[is-2236]: https://github.com/well-typed/hs-bindgen/issues/2236
[is-2242]: https://github.com/well-typed/hs-bindgen/issues/2242
[is-2243]: https://github.com/well-typed/hs-bindgen/issues/2243
[is-2246]: https://github.com/well-typed/hs-bindgen/issues/2246
[is-2264]: https://github.com/well-typed/hs-bindgen/issues/2264
[is-2266]: https://github.com/well-typed/hs-bindgen/issues/2266
[is-2280]: https://github.com/well-typed/hs-bindgen/issues/2280
[is-2287]: https://github.com/well-typed/hs-bindgen/issues/2287
[pr-1862]: https://github.com/well-typed/hs-bindgen/pull/1862
[pr-1892]: https://github.com/well-typed/hs-bindgen/pull/1892
[pr-1895]: https://github.com/well-typed/hs-bindgen/pull/1895
[pr-1917]: https://github.com/well-typed/hs-bindgen/pull/1917
[pr-1921]: https://github.com/well-typed/hs-bindgen/pull/1921
[pr-1955]: https://github.com/well-typed/hs-bindgen/pull/1955
[pr-2017]: https://github.com/well-typed/hs-bindgen/pull/2017
[pr-2021]: https://github.com/well-typed/hs-bindgen/pull/2021
[pr-2034]: https://github.com/well-typed/hs-bindgen/pull/2034
[pr-2068]: https://github.com/well-typed/hs-bindgen/pull/2068
[pr-2070]: https://github.com/well-typed/hs-bindgen/pull/2070
[pr-2075]: https://github.com/well-typed/hs-bindgen/pull/2075
[pr-2087]: https://github.com/well-typed/hs-bindgen/pull/2087
[pr-2091]: https://github.com/well-typed/hs-bindgen/pull/2091
[pr-2094]: https://github.com/well-typed/hs-bindgen/pull/2094
[pr-2136]: https://github.com/well-typed/hs-bindgen/pull/2136
[pr-2150]: https://github.com/well-typed/hs-bindgen/pull/2150
[pr-2164]: https://github.com/well-typed/hs-bindgen/pull/2164
[pr-2267]: https://github.com/well-typed/hs-bindgen/pull/2267
[pr-2281]: https://github.com/well-typed/hs-bindgen/pull/2281

## 0.1.0-alpha2 -- 2026-03-27

### Breaking changes

* Rename option `--enable-record-dot` to `--omit-field-prefixes`, which is more
  to the point.
* Occurrences of the `CFieldType`/`CBitfieldType` type families in
  class instance heads are now replaced by their definition.
* `--enable-blocks` CLI option renamed to `-fblocks`, matching `clang`
* Macro declarations are now handled internally using a separate namespace.
  Binding specifications and selection predicates now refer to macros using
  `macro`.  For example, a macro named `foo` is referred to as `macro foo`.
* For C function *declarations* that take arrays as arguments, generate Haskell
  function declarations that take pointers to their corresponding array
  *elements* as arguments. This uses the `Elem` associated type class from the
  new `IsArray` class. See [PR #1712][pr-1712].
* For C function *types* (.e.g, `typedef`s) that take arrays as arguments,
  generate Haskell function types (.e.g, `newtype`s) that take pointers to their
  corresponding array *elements* as arguments. This uses the `Elem` associated
  type class from the new `IsArray` class. See [PR #1712][pr-1712].
* Parse predicates have been removed. Now, `hs-bindgen` always parses and
  reifies all declarations, reducing code complexity and cognitive overhead
  imposed on users. To migrate, remove `--parse-*` command line client options,
  or the parse-related configuration option when using Template Haskell model.

### New features

* The `info include-graph` sub-command has received new options: `--include
  PCRE`, and `--exclude PCRE` allow fine-tuned choice of headers to include or
  exclude from the include graph; `--simple` reduces include graph verbosity,
  for example, by removing edge labels.
* Generate explicit export lists in preprocessor-generated modules, hiding
  internal `hs_bindgen_` helper bindings from the public API and documentation
  ([#76](https://github.com/well-typed/hs-bindgen/issues/76)). Export items
  are module-qualified (e.g. `Example.myFunc`) to avoid ambiguity with
  Prelude names.
* The command line client has a new `internal frontend` sub-command. It takes a
  `--pass` option (e.g. `internal frontend --pass select`), dumping the result
  of the provided frontend pass. Defaults to `adjust-types` (the final pass)
  when omitted.
* Add `--post-qualified-imports` flag to generate post-qualified imports
  (`import Data.Proxy qualified`) instead of pre-qualified imports. This adds
  the `ImportQualifiedPost` language extension to generated modules.
* Support top-level untagged structs and enums as global variables
  (e.g., `struct { int x; int y; } point;`). The untagged type is named
  after the global variable. Extern untagged declarations
  (e.g., `extern struct { .. } config;`) are rejected as unusable.
* Generate an `IsArray` instance for each newtype of a type with an `IsArray`
* Support unnamed bit-field declarations, used for padding.
* Generate bindings for nested struct and union declarations even if we failed
  to generate bindings for the enclosing struct or union. See [PR
  #1849][pr-1849].
* Generate bindings for nested anonymous structs and unions. See [PR
  #1839][pr-1839] and [PR #1869][pr-1869].

### Minor changes

* Support `language-c` 0.9.x through 0.10.2
  ([#1662](https://github.com/well-typed/hs-bindgen/issues/1662)).
* Re-export all global definitions used by `hs-bindgen` generated code from
  `hs-bindgen-runtime`. This may affect required packages when using
  `hs-bindgen` generated code. In particular, the packages `ghc-prim` and
  `primitive` are not required by `hs-bindgen` generated code anymore.
* Improve and disambiguate delayed parse trace messages.
* Improve error handling in `hs-bindgen` frontend, see [issue #1009][is-1009]

### Bug fixes

* Fix generation of documentation for record fields in Template Haskell mode
  with `OmitFieldPrefixes`. Previously, duplicate record fields induced "ambiguous
  occurrence" errors. This fix is only available for GHC versions 9.8 and newer.
  For older versions of GHC, we deactivated creation of documentation for record
  fields in Template Haskell mode.
* Generate bindings for `static` (non-`const`) declarations. Previously these
  were rejected as an unsupported, even though the duplicate-symbols warning
  suggested using `static`
  ([#1769](https://github.com/well-typed/hs-bindgen/issues/1769)).
* Wrap function names in parentheses in generated C wrappers (`(erf)(x)`
  instead of `erf(x)`) to prevent function-like macro expansion when a macro
  shadows the function name.
* Fix incorrect enum constant values for enums with unsigned underlying types
  (e.g. `enum : uint8_t`). Values above the signed range (such as 128 or 255
  for `uint8_t`) were incorrectly stored as negative numbers because
  `hs-bindgen` used the signed libclang API.
* Include `FunPtr` for macro-defined newtypes. See [PR #1711][pr-1711].
* Fix a panic that occurred in some cases when generating `_Aux` newtypes for
  function pointers. See [issue #1694][is-1694] and [PR #1724][pr-1724].
* Fix a panic that occurred when the argument to a `#include` is a macro. In
  Haddock documentation of declarations in the included header, we just
  document the filename of the header.
* Fix `--create-output-dirs` not creating directories for `--gen-binding-spec`
  output paths. See [issue #1806][is-1806].
* Skip functions whose parameters reference struct/union declarations that
  will not be visible outside of the function, including both forward
  references and inline definitions. This could indicate a missing `#include`
  in the C header. Previously, forward references caused a panic in
  `MangleNames`; now they are skipped with a warning.

[is-1009]: https://github.com/well-typed/hs-bindgen/issues/1009
[is-1694]: https://github.com/well-typed/hs-bindgen/issues/1694
[is-1806]: https://github.com/well-typed/hs-bindgen/issues/1806
[pr-1711]: https://github.com/well-typed/hs-bindgen/pull/1711
[pr-1712]: https://github.com/well-typed/hs-bindgen/pull/1712
[pr-1724]: https://github.com/well-typed/hs-bindgen/pull/1724
[pr-1839]: https://github.com/well-typed/hs-bindgen/pull/1839
[pr-1849]: https://github.com/well-typed/hs-bindgen/pull/1849
[pr-1869]: https://github.com/well-typed/hs-bindgen/pull/1869

## 0.1.0-alpha -- 2026-02-06

* First public pre-release.
