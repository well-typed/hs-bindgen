# Functions

## Introduction

This chapter discusses how `hs-bindgen` generates bindings for C functions.

## Safe vs unsafe foreign imports

When importing a C function, we can choose between two calling conventions:
`safe` and `unsafe`. The [Haskell 2010 Language Report states][haskell2010:ffi]:

> [...] an import declaration can specify, after the calling convention, the
> safety level that should be used when invoking an external entity. A safe call
> is less efficient, but guarantees to leave the Haskell system in a state that
> allows callbacks from the external code. In contrast, an unsafe call, while
> carrying less overhead, must not trigger a callback into the Haskell system.
> If it does, the system behaviour is undefined. [...] Note that a callback into
> the Haskell system implies that a garbage collection might be triggered after
> an external entity was called, but before this call returns. [...]

That is:
* A **safe** foreign import induces the GHC runtime system (RTS) to perform some
  bookkeeping. Garbage collection may occur during the function call.
* **Unsafe** foreign imports are faster but must not call back into Haskell.
  Since version 8.4, GHC guarantees that garbage collection does not occur
  during a function call with an unsafe import.


The [Haskell Unfolder Episode 36 "Discussing FFI"][unfolder:36] also provides
valid information with respect to the two foreign function calling conventions
and its unexpected interactions with the moving garbage collector of Haskell. In
particular, Edsko de Vries cautions that safe foreign imports may be problematic
when pointers are involved. The pointer targets may be moved by the Haskell
garbage collector during the execution of the safely imported foreign function,
leading to undefined behavior.

In summary, `hs-bindgen` does not favor one foreign function calling convention
over the other because it simply cannot know what is appropriate, and what is
dangerous. Instead, `hs-bindgen` allows users to choose the foreign import
safety. By default, in preprocessor mode,`hs-bindgen` generates two modules, one
for each import safety:

* `ModuleName.Safe` contains function imports using the `safe` calling
  convention
* `ModuleName.Unsafe` contains function imports using the `unsafe` calling
  convention

Both modules export identical APIs, differing only in their calling convention.
Users can import from whichever module best suits their needs.

When using Template Haskell or literate mode, `hs-bindgen` can only generate a
single module. By default, `hs-bindgen` will use `safe` foreign imports, but
users may choose to generate `unsafe` imports, or rename functions so they can
generate bindings for both calling conventions (see binding categories).

## Function addresses

### Function pointers

In theory, every C function is may be passed to other functions as a function
pointer. For example, consider the following two function signatures:

```c
extern int square(int);
extern int apply(int (*f)(int), int x); // apply f to x
```

We might use these functions as follows:

```c
int main() {
  printf("%d\n", apply(&square, 4)); // prints 16
}
```

To be able to pass C function pointers to other C functions through the Haskell
FFI, `hs-bindgen` generates a binding for each C function to the address of that
C function (i.e., a function pointer).

```haskell
foreign import {-# details elided #-} square
  :: FC.CInt -> IO FC.CInt

-- This is a wrapper around an internal foreign import. Details are elided.
square :: F.FunPtr (FC.CInt -> IO FC.CInt)

foreign import {-# details elided #-} apply
  :: F.FunPtr (FC.CInt -> IO FC.CInt) -> FC.CInt -> IO FC.CInt

-- This is a wrapper around an internal foreign import. Details are elided.
apply :: F.FunPtr ((F.FunPtr (FC.CInt -> IO FC.CInt)) -> FC.CInt -> IO FC.CInt)
```

Function pointers use stubs, just like bindings to global variables. See the
[Globals][manual:globals-guidelines] section of the manual for more information
about stubs.

Note that we also generate `apply`, even though we did not need it in this case.
`hs-bindgen` generates address stubs for *all* function declarations.

We might use these bindings as follows:

```haskell
main = do
  y <- apply square 4
  print y -- prints 16
```

### Implicit function to pointer conversion

In C, functions are not "first-class citizens", but *pointers to functions* can
be passed around freely. Typically, C code is explicit about the fact that it
deals with function pointers, but there are some cases where implicit conversion
happens, and we must take that into account when generating bindings.

One such case is when function parameters have function types. Quoted from the
["Function declarations" section][creference:fun-decl] of the C reference
website:

> * any parameter of function type is adjusted to the corresponding pointer type
>
>   ```c
>   int f(char g(double)); // declares int f(char (*g)(double))
>   int h(int(void)); // declares int h(int (*)(void))
>   ```

Another such case is when function names are used in expressions. Quoted from
the ["Implicit conversions" section][creference:fun-decl] of the C reference
website:

> Any function designator expression, when used in any context other than ...
> undergoes a conversion to the non-lvalue pointer to the function designated by
> the expression.
>
> ```c
> int f(int);
> int (*p)(int) = f; // conversion to &f
> (***p)(1); // repeated dereference to f and conversion back to &f
> ```

Technically, only the latter case is called an "implicit conversion" by the C
reference website. Still, the former case is similar in that a function type is
"converted" to the corresponding pointer type. That is, it is safe to use
function pointer values in place of function values (the latter is converted to
the former), and it is safe to use function pointer types in place of function
types (the latter is convert/adjusted to the former).

In the example below, the `f` argument of `apply1_pointer` is a pointer
argument, and no adjustments are needed. The `f` argument of `apply1_nopointer`
is a function type argument (we look through typedefs), so we adjust its type to
a pointer-to-function type. In the end, both C functions get Haskell bindings
with the exact same type.

```c
typedef int int2int(int);
extern int apply1_pointer_arg (int2int *, int);
extern int apply1_nopointer_arg (int2int, int);
```

```haskell
newtype Int2int = Int2int { unwrapInt2int :: CInt -> IO CInt }
foreign import {-# details elided #-} apply1_pointer_arg
  :: FunPtr Int2int -> CInt -> IO CInt
foreign import {-# details elided #-} apply1_nopointer_arg
  :: FunPtr Int2int -> CInt -> IO CInt
```

Similarly, the address stubs `apply1_pointer_arg` and `apply1_nopointer_arg` that
we generate (see the ["Function pointers" section](#function-pointers)) would
get the exact same type as the other.

Note that parameters of function type can occur almost anywhere where types
normally can occur, with some minor restrictions. For example: variables,
function results, union fields and struct fields are not allowed to have a
function type. However, they can still have a *pointer-to-*function type. And
the pointed-to function type can have parameters of function type. So, for
variables, function results, union fields and struct fields, any parameter of
function type (we look through typedefs) is recursively adjusted to the
corresponding pointer type.

```c
extern int (* const apply1_nopointer_res (void)) (int2int, int);

extern int (* const apply1_nopointer_var) (int2int, int);

struct Apply1Struct {
  int (* const apply1_nopointer_struct_field)(int2int, int);
};
extern const struct Apply1Struct apply1_struct;

union Apply1Union {
  int (* const apply1_nopointer_union_field)(int2int, int);
};
extern const union Apply1Union apply1_union;
```

```haskell
foreign import {-# details elided #-} apply1_nopointer_res
  :: IO (FunPtr (FunPtr Int2int -> CInt -> IO CInt))

apply1_nopointer_var :: FunPtr (
     FunPtr Int2int
  -> CInt
  -> IO CInt
  )

data Apply1Struct = Apply1Struct
  { apply1Struct_apply1_nopointer_struct_field ::
      FunPtr (
           FunPtr Int2int
        -> CInt
        -> IO CInt
        )
  }
apply1_struct :: Apply1Struct

newtype Apply1Union = Apply1Union
  { unwrapApply1Union :: ByteArray
  }
instance ( ty ~ FunPtr (FunPtr Int2int -> CInt -> IO CInt)
         ) => GHC.Records.HasField "apply1Union_apply1_nopointer_union_field" Apply1Union ty where
instance ( ty ~ FunPtr (FunPtr Int2int -> CInt -> IO CInt)
         ) => GHC.Records.Compat.HasField "apply1Union_apply1_nopointer_union_field" Apply1Union ty where
apply1_union :: Apply1Union
```

## Conversion between Haskell functions and C functions

Beyond generating type definitions for function pointers and handling implicit
conversions, `hs-bindgen` generates the additional FFI imports needed to
convert between Haskell functions and C function pointers in both directions.

### Auxiliary `_Aux` types

For each typedef function pointer type in the C API, `hs-bindgen` generates
two related types. Given:

```c
typedef void (*ProgressUpdate)(int percentComplete);
```

We generate:

```haskell
newtype ProgressUpdate_Aux = ProgressUpdate_Aux
  { unwrapProgressUpdate_Aux :: CInt -> IO ()
  }

newtype ProgressUpdate = ProgressUpdate
  { unwrapProgressUpdate :: FunPtr ProgressUpdate_Aux
  }
```

The `_Aux` auxiliary type represents the Haskell function signature, while
the main type wraps the `FunPtr` to that signature. This separation mirrors
how C distinguishes between a function pointer and the function it points to.

These auxiliary types are generated for any (number of) function type
indirections. For example, we would generate the same `ProgressUpdate_Aux` type
if  `ProgressUpdate` had been defined with multiple indirections (array, then
const qualifier, then pointer) like so:

```c
typedef void (* const ProgressUpdate[3])(int percentComplete);
```

### Wrapper and dynamic imports

For function pointer types that are actually used by the C API, `hs-bindgen`
generates both `"wrapper"` and `"dynamic"` foreign import stubs. These provide
bidirectional conversion between Haskell functions and C function pointers:

```haskell
-- Create a C-callable function pointer from a Haskell function
foreign import ccall "wrapper" <somehash1> ::
     ProgressUpdate_Aux
  -> IO (FunPtr ProgressUpdate_Aux)

-- Convert a C function pointer back to a Haskell function
foreign import ccall "dynamic" <somehash2> ::
     FunPtr ProgressUpdate_Aux
  -> ProgressUpdate_Aux
```

These stubs are abstracted over two type classes in order to offer a better
API to the end user. The following instances are also generated:

```haskell
instance ToFunPtr ProgressUpdate_Aux where
  toFunPtr = <somehash1>

instance FromFunPtr ProgressUpdate_Aux where
  fromFunPtr = <somehash2>
```

In library mode, when a types module is in an import cycle, the stubs and
the instances move to a module of their own, `ModuleName.Callback`, which is
generated only when there are stubs to put in it. The instances are orphan
there (the type lives in the types module), and no generated module imports
`ModuleName.Callback`, so import it where you use them:
`import ModuleName.Callback ()`.

The function type of a typedef has these instances for its newtype
(`ProgressUpdate_Aux` above). Any other function type, such as the type of a
function pointer argument, has them only if at least one of the types of its
arguments or result contains at least one domain-specific type. This check is
done recursively so higher-order functions will be inspected correctly.

A function type that passes a struct, union or complex value has no
instances, because the Haskell FFI cannot pass these values directly;
`hs-bindgen` reports this with an info message.

For the purpose of instance generation, **domain-specific types** are types
defined in the generated bindings for the specific C library being bound,
such as:
- Structs and their fields
- Enums and typedefs
- Function pointer wrapper types

Conversely, **non-domain-specific types** are standard FFI types from GHC's
base libraries, such as `CInt`, `CDouble`, `Ptr a`, `IO ()`, etc.

For example:
- `ProgressUpdate_Aux` with type `CInt -> IO ()` **will** get instances
  because `ProgressUpdate_Aux` itself is domain-specific.
- A hypothetical function pointer type `CInt -> IO CInt` **will not** get
  instances because both `CInt` and `IO CInt` are non-domain-specific.

This distinction is important to avoid orphan instances and to prevent
generating multiple instances for the same type signature when binding
different C libraries.

#### Wrapping Haskell functions

To pass a Haskell function as a callback to C, use `toFunPtr` or the
`withFunPtr` bracket combinator:

```haskell
import HsBindgen.Runtime.Prelude

myCallback :: ProgressUpdate_Aux
myCallback = ProgressUpdate_Aux $ \progress ->
  putStrLn $ "Progress: " ++ show progress ++ "%"

-- Preferred: automatic cleanup with withFunPtr
withFunPtr myCallback $ \funPtr -> do
  onProgressChanged (ProgressUpdate funPtr)

-- Or manually manage the function pointer lifetime with bracket
bracket
  (toFunPtr myCallback)
  freeHaskellFunPtr
  (\funPtr -> onProgressChanged (ProgressUpdate funPtr))
```

#### Unwrapping function pointers

To call a function pointer returned from C, use `fromFunPtr`:

```haskell
do
  validatorFunPtr <- getValidator
  -- validatorFunPtr :: DataValidator

  -- Extract the FunPtr and convert to Haskell function
  let validator = fromFunPtr (unwrapDataValidator validatorFunPtr)
  result <- unwrapDataValidator_Aux validator 42
```

### Example: struct with function pointer fields

Function pointers frequently appear as struct fields for registering handlers:

```c
struct MeasurementHandler {
  void (*onReceived)(struct Measurement *data);
  int (*validate)(struct Measurement *data);
  void (*onError)(int errorCode);
};

void registerHandler(struct MeasurementHandler *handler);
```

In Haskell we can make use of `toFunPtr` to construct the `MeasurementHandler`
record. The types of these fields have no typedef, so there are no `_Aux`
newtypes to wrap the functions in; we pass them to `toFunPtr` directly. The
instance for the type of `onError`, `CInt -> IO ()`, comes from
`hs-bindgen-runtime`, because the type is not domain-specific.

```haskell
alloca $ \handlerPtr -> do
  onReceivedPtr <- toFunPtr $ \dataPtr -> do
    measurement <- peek dataPtr
    print measurement

  validatePtr <- toFunPtr $ \dataPtr -> do
    -- validation logic
    return 1

  onErrorPtr <- toFunPtr $ \errorCode ->
    putStrLn $ "Error: " ++ show errorCode

  poke handlerPtr $ MeasurementHandler
    { measurementHandler_onReceived = onReceivedPtr
    , measurementHandler_validate = validatePtr
    , measurementHandler_onError = onErrorPtr
    }

  registerHandler handlerPtr
```

## Userland CAPI

GHC's foreign function interface has limitations on which C functions can be
imported directly. For example, GHC cannot import functions that take or return
structs by value. To work around these limitations, `hs-bindgen` generates C
wrapper functions that can be imported by GHC, and then generates Haskell
bindings to these wrappers instead of to the original C functions.

This approach is similar to GHC's `capi` calling convention, which also
generates C wrappers to handle features that the FFI cannot express directly.
However, by generating these wrappers ourselves at the userland level, we can
extend the set of supported function signatures beyond what GHC's `capi`
provides. For instance, we can handle by-value struct arguments and return
values, which `capi` does not support.

The generated wrappers use hash-based names to prevent potential name
collisions. For example, a C function `print_point` might have a wrapper named
`hs_bindgen_test_example_a1b2c3d4e5f6g7h8`:

```c
// Generated C wrapper
void hs_bindgen_test_example_a1b2c3d4e5f6g7h8 ( struct point * arg1 ) {
  print_point ( arg1 );
}
```

```haskell
-- Generated Haskell import
foreign import ccall "hs_bindgen_test_example_a1b2c3d4e5f6g7h8"
  print_point :: Ptr Point → IO ()
```

This hash-based naming ensures that even if multiple functions have similar
names or signatures, their wrappers will have unique names, avoiding linker
errors from symbol collisions.

This userland CAPI approach is used for all function imports in `hs-bindgen`,
not just those with features GHC cannot handle directly. This provides a
uniform interface and makes it straightforward to add support for additional
C features in the future.

### By-value `struct` arguments or return values

The GHC FFI does not support passing structs by value to or from C functions.
For example, consider:

```c
struct point byval ( struct point p );
```

This function cannot be imported directly. Instead, `hs-bindgen` generates a C
wrapper that accepts and returns structs by pointer, performing the necessary
conversions:

```c
void hs_bindgen_example_9a8b7c6d5e4f3210 ( struct point * arg
                                         , struct point * res ) {
  * res = byval (* arg );
}
```

This wrapper is then imported in Haskell:

```haskell
foreign import ccall safe "hs_bindgen_example_9a8b7c6d5e4f3210"
    byval_wrapper :: Ptr Point → Ptr Point → IO ()
```

Finally, we generate a Haskell wrapper function that recovers the original
by-value semantics: `with` writes the argument to a buffer, and
`allocaAndReadRaw` reads the result from one:

```haskell
byval :: Point → IO Point
byval p =
  with p $ \ arg →
  allocaAndReadRaw $ \ res →
    byval_wrapper arg res
```

Writing an argument needs `StaticSize` and `WriteRaw` instances of its type,
and reading a result `StaticSize` and `ReadRaw`. If the type lacks them (for
example, an opaque `struct`, or a `struct` with a flexible array member),
`hs-bindgen` does not generate a binding for the function, and issues a
warning.

### Static inline functions

A common idiom in C is the use of `static inline` functions, such as

```c
static inline int mod_10(int x) { return x % 10; }
```

Such functions are declared in a header file; they are `inline` to encourage the
C compiler to inline them at use sites, and they are `static` because otherwise
every C file that would `#include` this header would contain a copy of this
function, resulting in duplicate symbols.

From the perspective of `hs-bindgen`, these look like ordinary functions,
and we will generate

```haskell
foreign import ccall safe "<userland CAPI wrapper>"
  mod_10 :: CInt -> IO CInt
```

## Function attributes

C functions can carry compiler-specific attributes such as `__attribute__((const))`
or `__attribute__((pure))`. `hs-bindgen` recognises common GCC and Clang function
attributes and interprets them when generating bindings. In particular, `const`
and `pure` attributes affect the generated type signatures. For example, given

```c
int square (int) __attribute__ ((const));
int hash (char *) __attribute__ ((pure));
```

`hs-bindgen` generates bindings that reflect these attributes. A `const`
function is pure in the Haskell sense, so the binding omits `IO`. A `pure`
function may read from memory, so `IO` is retained. The generated Haddock
documentation also records the attribute:

```haskell
{-| Marked @__attribute((const))__@

    __C declaration:__ @square@

    ...
-}
square :: CInt -> CInt

{-| Marked @__attribute((pure))__@

    __C declaration:__ @hash@

    ...
-}
hash :: Ptr CChar -> IO CInt
```

Other attributes such as `deprecated`, `noreturn`, `malloc`, `nonnull`, and so
on do not currently appear in the generated documentation, but the bindings
themselves are still generated.

## Unsupported: variadic functions

We do not generate bindings for variadic functions, i.e., functions using `...`
or `va_list` parameters ([#53][issue:53]):

```c
void f(const char* fmt, ...);
void g(const char* fmt, va_list args);
```

These functions are skipped (with a warning) during binding generation. Other
non-variadic functions in the same header are not affected. For example, given

```c
void f(const char* fmt, ...);
void h();
```

`hs-bindgen` will generate a binding for `h` but not for `f`.

The Haskell FFI does not have direct support for variadic calling conventions,
so supporting variadic functions would require a fundamentally different
approach such as generating fixed-arity wrappers for each call site. If you need
to call a specific variadic function from Haskell, you can write a manual
`foreign import` declaration for a fixed-arity version of the call.



<!-- sources and references -->

[creference:fun-decl]: https://en.cppreference.com/w/c/language/function_declaration.html#Explanation
[haskell2010:ffi]: https://www.haskell.org/onlinereport/haskell2010/haskellch8.html
[issue:53]: https://github.com/well-typed/hs-bindgen/issues/53
[manual:globals-guidelines]: globals.md#guidelines-for-binding-generation
[unfolder:36]: https://www.youtube.com/watch?v=IMrBTx7aYjs&list=PLD8gywOEY4HaG5VSrKVnHxCptlJv2GAn7&index=37
