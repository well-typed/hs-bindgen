# Clang options

`hs-bindgen` uses the [`libclang`][libclang] interface to the [Clang][clang]
compiler to parse C header files.  Clang provides various options that determine
how the header files are parsed.  Note that, in some cases, options affect which
preprocessor macros are defined.

## Command-line options

`hs-bindgen` passes [Clang command-line options][clang:docs:cli] to `libclang`.
Some common options are managed by `hs-bindgen`, but you can configure arbitrary
options as well.

When using `hs-bindgen-cli preprocess`, Clang options may be specified as
command-line options.  Common options are exposed as `hs-bindgen-cli`
command-line options, while arbitrary Clang options may be passed using
`--clang-option-before`, `--clang-option`, `--clang-option-after`, or
the environment variable `BINDGEN_EXTRA_CLANG_ARGS`.

Options are passed to Clang in the following order:

1. `--clang-option-before` options
2. Clang options managed by `hs-bindgen` (include directories, etc.)
3. `--clang-option` options
4. `BINDGEN_EXTRA_CLANG_ARGS` options (see below)
5. `--clang-option-after` options

See `hs-bindgen-cli preprocess --help` for details about which options are
managed by `hs-bindgen`.

> [!IMPORTANT]
> Clang options configure the *generation* stage only: they are not forwarded to
> the C compiler that GHC uses to compile the generated bindings. In particular,
> a macro defined with `-D` via `--clang-option` or `BINDGEN_EXTRA_CLANG_ARGS`
> holds while the headers are parsed but not while the generated C wrapper
> source is compiled. Use a `#define` root directive (`--hash-define NAME
> VALUE`, or `hashDefine` in Template Haskell) to define a macro for all C
> stages at once. See [C stages][manual:c-stages].

Example:

```console
hs-bindgen-cli preprocess \
  -I include \
  --clang-option="-std=gnu23" \
  --module Foo \
  --hs-output-dir src \
  foo.h
```

## Environment variables

Clang options may also be set using the `BINDGEN_EXTRA_CLANG_ARGS` environment
variable.  This is particularly useful when setting environment-specific
configuration that may not be hard-coded in the source code.

As the order above shows, these options come after those specified via
`--clang-option` (`argsInner` in the Template Haskell API) and before those
specified via `--clang-option-after` (`argsAfter`). Which one takes precedence
depends on the option:

* When Clang uses the last occurrence of an option, as it does for `-std` and
  `--target`, the environment variable overrides `--clang-option`. Use
  `--clang-option-after` to override the environment variable.
* Clang searches `-I` directories in the order in which they are specified.
  Directories specified via `-I` or `--clang-option` are therefore searched
  before those in the environment variable.

Values are split into command-line arguments, respecting shell escapes.  For
example, the following two values parse to the same arguments:

```sh
BINDGEN_EXTRA_CLANG_ARGS="arg1\ with\ whitespace\ endOfArg1 arg2"
BINDGEN_EXTRA_CLANG_ARGS="\"arg1 with whitespace endOfArg1\" arg2"
```

Note that use of this environment variable is consistent with
[`rust-bindgen`][rust-bindgen:env], but we do *not* support target-specific
environment variables.



<!-- sources and references -->

[clang]: https://clang.llvm.org/
[clang:docs:cli]: https://clang.llvm.org/docs/ClangCommandLineReference.html
[libclang]: https://clang.llvm.org/doxygen/group__CINDEX.html
[manual:c-stages]: c-stages.md
[rust-bindgen:env]: https://github.com/rust-lang/rust-bindgen?tab=readme-ov-file#environment-variables
