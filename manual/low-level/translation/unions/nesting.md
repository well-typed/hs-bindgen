# Nesting

A nested union is a union inside another struct or union. There are many ways to
declare nested union, which are all supported by `hs-bindgen`.

In this manual section, we will show examples for the different ways of
declaring nested union and the bindings that are generated for them. We will use
a running example where we declare a `size` union that represents either a
circle radius or the length of the side of a square, and we declare a `shape`
struct, which includes a nested `size` and union tag. For each example we will
show what the Haskell bindings look like, focussing on the datatype declarations
and omitting other declarations like type class instances. We will only show
what the union-in-struct case looks like, but note that it works the same for
any nesting of structs and unions, in any order, and even recursively. See also
the [Structs/Nesting][manual:structs/nesting] manual section.

Nesting does not introduce a [scope][creference:scope] of its own. If the nested
union has a [tag][manual:terminology-tag], that tag is visible from its
declaration onwards with the same scope the enclosing union is declared in; for
declarations at [file scope][manual:terminology-file-scope], this is the rest of
the [translation unit][manual:terminology-translation-unit]. An
[untagged][manual:terminology-untagged-structunionenum] nested union cannot be
referred to elsewhere.

## Preliminaries

C unions do not carry any information about which alternative of the union is
used, so we need to store some information outside of the union to whether the
union is holding a radius or a length. For this, we define a `shape_tag` enum,
which can either be a circle (with a radius), or a square (with a length of a
side):

```c
enum shape_tag { circle, square };
```

This creates the following bindings:

```hs
newtype Shape_tag
pattern Circle :: Shape_tag
pattern Square :: Shape_tag
```

## Example A

The most straightforward way to declare nested unions is by declaring `size`
before `shape`, and then referring to `size` from the `shape` declaration:

```c
union sizeA {
  float radius;
  int length;
};

struct shapeA {
  enum shape_tag tag;
  union sizeA size;
};
```

This creates the following bindings:

```hs
newtype SizeA
-- Fields can be get or set using:
-- > get @"sizeA_radius" :: SizeA  -> CFloat
-- > set @"sizeA_radius" :: CFloat -> SizeA
-- > get @"sizeA_length" :: SizeA  -> CInt
-- > set @"sizeA_length" :: CInt   -> SizeA

data ShapeA = ShapeA
  { shapeA_tag  :: Shape_tag
  , shapeA_size :: SizeA
  }
```

## Example B

Alternatively, the `size` declaration could be moved into the `shape`
declaration. Note that this code likely results in a compiler warning
("Declaration does not declare anything" in Clang), but the warning can be
ignored:

```c
struct shapeB {
  enum shape_tag tag;
  union sizeB {
    float radius;
    int length;
  };
  union sizeB size;
};
```

The `size` union has a top-level scope, even if its declaration is nested in the
`shape` struct. As a result, we would get the same bindings as before (modulo
the struct/union names):

```hs
newtype SizeB
-- Fields can be get or set using:
-- > get @"sizeB_radius" :: SizeB  -> CFloat
-- > set @"sizeB_radius" :: CFloat -> SizeB
-- > get @"sizeB_length" :: SizeB  -> CInt
-- > set @"sizeB_length" :: CInt   -> SizeB

data ShapeB = ShapeB
  { shapeB_tag  :: Shape_tag
  , shapeB_size :: SizeB
  }
```

## Example C

Alternatively, the `size` declaration could be merged together with a field
declaration. This also removes the compiler warning from example B:

```c
struct shapeC {
  enum shape_tag tag;
  union sizeC {
    float radius;
    int length;
  } size;
};
```

The `size` union still has a top-level scope (so we could potentially refer to
it from other fields too). As a result, we would get the same bindings as before
(modulo the struct/union names):

```hs
newtype SizeC
-- Fields can be get or set using:
-- > get @"sizeC_radius" :: SizeC  -> CFloat
-- > set @"sizeC_radius" :: CFloat -> SizeC
-- > get @"sizeC_length" :: SizeC  -> CInt
-- > set @"sizeC_length" :: CInt   -> SizeC

data ShapeC = ShapeC
  { shapeC_tag  :: Shape_tag
  , shapeC_size :: SizeC
  }
```

## Example D

When the `size` union declaration appears in a field declaration like before, we
can optionally omit the `size` union name:

```c
struct shapeD {
  enum shape_tag tag;
  union {
    float radius;
    int length;
  } size;
};
```

A downside here is that we can only have a single field referring to the untagged
union because we can not refer to the untagged union from a different field. In
such cases, we generate a Haskell name for the untagged union based on the name
of the parent object (i.e., struct) and the field name. The Haskell bindings
would look like this:

```hs
newtype ShapeD_size
-- Fields can be get or set using:
-- > get @"shapeD_size_radius" :: ShapeD_size -> CFloat
-- > set @"shapeD_size_radius" :: CFloat      -> ShapeD_size
-- > get @"shapeD_size_length" :: ShapeD_size -> CInt
-- > set @"shapeD_size_length" :: CInt        -> ShapeD_size

data ShapeD = ShapeD
  { shapeD_tag  :: Shape_tag
  , shapeD_size :: ShapeD_size
  }
```

## Example E

Finally, we could leave out the name of the `size` field as well. Now the field
becomes an *implicit* field and the nested union becomes an *anonymous* union.
The definition of anonymous unions can be found in the [C
reference][creference:union]:

> An unnamed member of a union whose type is a union without name is known as
> anonymous union.

```c
struct shapeE {
  enum shape_tag tag;
  union {
    float radius;
    int length;
  };
};
```

In this case, we generate a Haskell name for both the untagged union and the
unnamed field. First, the unnamed field is named after the first field of the
anonymous union. The field name is also prefixed with "anon'" to highlight that
the field is created for an anonymous struct/union. The tick ensures that this
name can not clash with any existing C fields because ticks are not allowed in C
identifiers.

Informally, this transforms the C code to:

```c
struct shapeE {
  enum shape_tag tag;
  union {
    float radius;
    int length;
  } anon'radius;
};
```

Then, the anonymous union is named as in example D: We generate a Haskell name
for the untagged union based on the name of the parent object (i.e., struct) and
the *newly assigned* field name. This leads to the following Haskell bindings:

```hs
newtype ShapeE_anon'radius
-- Fields can be get or set using:
-- > get @"shapeE_anon'radius_radius" :: ShapeE_anon'radius -> CFloat
-- > set @"shapeE_anon'radius_radius" :: CFloat             -> ShapeE_anon'radius
-- > get @"shapeE_anon'radius_length" :: ShapeE_anon'radius -> CInt
-- > set @"shapeE_anon'radius_length" :: CInt               -> ShapeE_anon'radius

data ShapeE = ShapeE
  { shapeE_tag         :: Shape_tag
  , shapeE_anon'radius :: ShapeE_anon'radius
  }
```

This naming approach works from the bottom up if there are recursively nested
anonymous unions: we first name fields at the bottom of the nesting hierarchy,
and we work our way upwards from there. The naming of untagged unions then
follows the usual rules.

If these generated names are too unwieldy, they can always be customised using
[prescriptive binding specifications][manual:usage/binding-specs]. Moreover,
they can be shortened considerably by omitting field prefixes.

### Indirect fields

In C, *named* fields of an anonymous union can be accessed from the parent union *as if*
they were fields of the parent union. This works recursively: if there are
multiple levels of anonymous unions, then their fields can be accessed from the
(top-level) parent union. Generated Haskell bindings reflect this behaviour by
providing class instances for such *indirect* fields as if they were any other direct
field. For example, `HasField` instances such as:

```hs
instance HasField "shapeE_radius" ShapeE CFloat
instance HasField "shapeE_length" ShapeE CInt
```

Indirect fields are not represented in the Haskell datatype that is generated
for a union, just like any other direct field. As such, users can treat indirect
fields as any other field, including in the context of: the [pointer
manipulation API][manual:pointer-manipulation-api], and [record dot
syntax][manual:record-dot-syntax].

Exceptions:

* Indirect fields are not yet supported in [binding
  specifications][manual:binding-specifications] ([issue #2178][is-2178])

### Limitations

For technical reasons we can only generate bindings for anonymous unions that
have at least one named (direct/indirect) field. Empty anonymous unions and
anonymous unions with only padding (specified using unnamed bit-fields) are not
supported. A warning-level trace message will be emitted in this case.



<!-- sources and references -->

[creference:scope]: https://en.cppreference.com/w/c/language/scope.html
[creference:union]: https://en.cppreference.com/w/c/language/union.html
[is-2178]: https://github.com/well-typed/hs-bindgen/issues/2178
[manual:binding-specifications]: ../../usage/binding-specifications.md
[manual:pointer-manipulation-api]: ../pointer-manipulation.md
[manual:record-dot-syntax]: ../record-dot-syntax.md
[manual:structs/nesting]: ../structs/nesting.md
[manual:terminology-file-scope]: ../../../terminology.md#file-scope
[manual:terminology-tag]: ../../../terminology.md#tag
[manual:terminology-translation-unit]: ../../../terminology.md#translation-unit
[manual:terminology-untagged-structunionenum]: ../../../terminology.md#untagged-structunionenum
[manual:usage/binding-specs]: ../../usage/binding-specifications.md
