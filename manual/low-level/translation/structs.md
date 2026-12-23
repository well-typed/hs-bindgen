# Structs

In this section we will consider the details of translating
[C structures][wikipedia:struct] (`struct`s). The examples are available in the
[C header file `structs.h`][header:struct.h].

In the [Introduction][manual:introduction], we have seen bindings created for a
tagged C `struct` (structure) storing a triple of integers:

```c
struct triple {
  int a;
  int b;
  int c;
};
```

```haskell
data Triple = Triple
  { triple_a :: CInt
  , triple_b :: CInt
  , triple_c :: CInt
  }
  deriving stock (Eq, Show)

instance F.Storable Triple where ...
```

## Structures with and without `typedef`

Adding a `typedef` matching the tag of the structure, or using a `typedef` in
place of a structure tag, does not change the generated bindings. For more
details, see the [section on name generation][manual:generated-names].

```c
typedef struct triple triple;
```

Adding a `typedef` with a new name induces generation of a `newtype`.

```c
typedef struct triple triple_t;
```

```haskell
newtype Triple_t = Triple_t { unwrapTriple_t :: Triple }
  deriving stock   (Eq, Show)
  deriving newtype (Storable)
```

## Zero values

In some cases an uninitialised struct value is required. In such cases, the
`zero` function from the `IsStruct` class provides a suitable struct value.
Instances of `IsStruct` are generated automatically for generated struct types.
Zero values are specially useful in combination with [record dot
syntax][manual:record-dot-syntax-zero-values].

## Nesting

See the [Structs/Nesting][manual:structs/nesting] manual section.

## Bit-fields

[_Bit-fields_][wikipedia:bit-field] are fields of structs (or unions) with a
field width defined in number of bits. For example,

```c
struct aula_setup {
  char window_id;
  int tilt : 1;
  int close_blinds : 1;
  char projector_id;
  int power_mode : 2;
};
```

declares a structure with two member flags `tilt`, and `close_blinds`, covering
1 bit of memory, as well as a member `power_mode` covering two bits. The
generated Haskell bindings expose the non-standard alignment of the C
structure through their `ReadRaw`/`WriteRaw` instances (which their `Storable`
instance is derived from):

```haskell
data Aula_setup = Aula_setup
  { aula_setup_window_id    :: CChar
  , aula_setup_tilt         :: CInt
  , aula_setup_close_blinds :: CInt
  , aula_setup_projector_id :: CChar
  , aula_setup_power_mode   :: CInt
  }
  deriving stock (Eq, Generic, Show)

instance Marshal.StaticSize Aula_setup where
  staticSizeOf = \_ -> (4 :: Int)
  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Aula_setup where
  readRaw =
    \ptr0 ->
          pure Aula_setup
      <*> HasCField.readRaw (Proxy @"aula_setup_window_id") ptr0
      <*> HasCBitfield.peek (Proxy @"aula_setup_tilt") ptr0
      <*> HasCBitfield.peek (Proxy @"aula_setup_close_blinds") ptr0
      <*> HasCField.readRaw (Proxy @"aula_setup_projector_id") ptr0
      <*> HasCBitfield.peek (Proxy @"aula_setup_power_mode") ptr0

instance Marshal.WriteRaw Aula_setup where
  writeRaw = ...

deriving via Marshal.EquivStorable Aula_setup instance Storable Aula_setup
```

As you can see, the `hs-bindgen` runtime, which is required when the bindings
are used, provides some helper functions. For example,

```haskell
peek :: (HasCBitfield a field, ...) => Proxy field -> Ptr a -> IO (CBitfieldType a field)
```

from `HsBindgen.Runtime.HasCBitfield` obtains the bit-field member `field`
directly from its bit offset and width within `a`, without touching
neighbouring fields.

`HasCBitfield.peek` and `poke` need a `Bitfield` instance of the Haskell type
of the bit-field. If the type lacks it, for example a type from an external
binding specification that does not list `Bitfield`, the struct gets no
`ReadRaw`, `WriteRaw`, `Storable` and `IsStruct` instances, and `hs-bindgen`
warns. The other fields remain accessible through the pointer API; the
bit-field itself cannot be read or written.

## Flexible array members

Members of unknown size can only appear at the end of structure declarations.
These are called [_flexible array members_ (FLAMs)][wikipedia:flam]. For
example,

```c
struct surname {
  int len;
  char data[];
};
```

Note: The `sizeof` C operator, when applied to a structure with a FLAM, gives
the size of the structure as if the FLAM were empty.

In a similar spirit, and since we do not know the length of the FLAM,
`hs-bindgen` generates an auxiliary data type that only contains the fixed-size
members of the structure

```haskell
data Surname_Aux = Surname
  { surname_len :: CInt
  }
```

We provide additional tools to handle the FLAM. First, `hs-bindgen` provides a
type synonym

```haskell
type Surname = WithFlam FC.CChar Surname_Aux
```

`WithFlam` is exported by the module `HsBindgen.Runtime.FLAM`, which is part of
the `hs-bindgen-runtime` package. `WithFlam` is a tiny wrapper around the
auxiliary data type

```haskell
data WithFlam elem aux = WithFlam
    { -- Underlying data structure without
      aux  :: !aux
      -- We use the word "flam" for the flexible array member of the struct.
      -- We use the word "vector" to refer to its Haskell representation (as a
      -- vector).
    , flam :: {-# UNPACK #-} !(VS.Vector elem)
    }
```

`hs-bindgen` does not know the length of the FLAM, which can be defined by the
user, if known

```haskell
class Offset elem aux => NumElems elem aux | aux -> elem where
  numElems :: aux -> Int
```

Let us define such an instance

```haskell
instance NumElems FC.CChar Surname_Aux where
  numElems :: Surname_Aux -> Int
  numElems x = fromIntegral (surname_len x)
```

Then, we can use the FLAM-specific `peek` and `poke` functions `FLAM.peek`,
and `FLAM.poke`. The type signatures specialized to `Surname` are

```haskell
peek :: (Storable Surname_Aux, Storable CChar, NumElems CChar Surname_Aux)
  => Ptr Surname -> IO Surname

poke :: (Storable Surname_Aux, Storable CChar, NumElems CChar Surname_Aux)
  => Ptr Surname -> Surname -> IO ()
```

The Haskell code of the manual shows an example of how to use the generated
binding of a structure with FLAM,

```haskell
    -- We need to allocate an array, we do that using the "IncompleteArray"
    -- module, also available in the `hs-bindgen` runtime.
    let arr = IA.fromList $ fmap FC.castCharToCChar "Rich"
    bracket (IsA.withElemPtr arr $ \ptr -> surname_alloc (PtrConst.unsafeFromPtr ptr)) surname_free $
      \ptr -> do
        surname <- readRaw ptr
        putStrLn $ "The length of the surname is: " <> show (FLAM.numElems surname.aux)
        print $ VS.map castCCharToChar $ FLAM.flam surname
```

## Opaque structs

Opaque objects conceal their implementation details, providing an interface that
ensures specific constraints are maintained throughout the object's lifetime.
For example,

```c
struct square;

struct square *create_square(double side_length);
```

Consequently, `hs-bindgen` generates an opaque data type, while also generating
bindings for the provided interface:

```haskell
data Square

foreign import ccall safe "Structs_create_square" create_square
  :: CDouble -> IO (Ptr Square)
```

Note that opaque types do not get a `Storable` instance, and therefore can not be
used by value.



<!-- sources and references -->

[header:struct.h]: ../../c/structs.h
[manual:generated-names]: generated-names.md
[manual:introduction]: ../introduction.md
[manual:record-dot-syntax-zero-values]: record-dot-syntax.md#zero-values
[manual:structs/nesting]: structs/nesting.md
[wikipedia:bit-field]: https://en.wikipedia.org/wiki/Bit_field
[wikipedia:flam]: https://en.wikipedia.org/wiki/Flexible_array_member
[wikipedia:struct]: https://en.wikipedia.org/wiki/Struct_(C_programming_language)
