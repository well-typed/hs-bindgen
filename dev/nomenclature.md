Since we use various types of predicates, we agree on the following
nomenclature:

- In the `Parse` pass, we either _succeed_, _do not attempt_ (the declaration
  is unavailable on this platform, or `libclang` does not know its
  availability), or _fail_ to parse a declaration.
- In the `Select` pass, we either _select_ or _deselect_ a declaration.
- Prescriptive binding specifications can _omit_ types; a declaration can be
  _extern_ due to an external binding specification.
- Edges of the `DeclUse`/`UseDecl` graph are labelled with a `Dependency`: the
  dependent either _needs the shape_ (`NeedsShape`) or _needs the name only_
  (`NeedsNameOnly`) of the dependency. We avoid the old _by-value_/_by-reference_
  framing.
- A declaration's _dependency edges_ go to the declarations it uses; its _use
  edges_ come from the declarations that use it.

The declaration database (`HsBindgen.Frontend.DeclDB`) has one entry per
declaration. The kind of the entry says what we generate for it:

- _active_: a binding, from the declaration we have at the current pass;
- _squashed_: the binding of the target, into which the typedef was squashed;
- _external_: nothing, because an external binding specification defines it
  elsewhere;
- _not selected_: nothing, because the configuration does not ask for it;
  its users cannot be selected. A prescriptive binding specification
  _omitted_ it, or `Select` _deselected_ it;
- _unusable_: nothing at all; we failed or did not attempt to parse it, its
  name conflicts, or a later pass _failed_ on it (the macro language or the
  name mangler).

An entry of any other kind is _usable_.

In particular,
- we avoid the terms _exclude_, and _skip_.
- we use the term _omit_ exclusively for the effect of prescriptive binding
  specifications.

Generated code goes to Haskell modules, and we name them at two levels:

- A _module_ (`Hs.ModuleName`) is one Haskell module, which one file defines,
  such as `Lib.Point.Safe`.
- A _base module_ (`BaseModuleName`) is the name of a family of modules, one per
  binding category (see `fromBaseModuleName`). The types module has the name of
  the base module itself, such as `Lib.Point`, and the other modules add a
  suffix, such as `.Safe`. Single-header mode has one base module, given by
  `--module`. Library mode gives each unit its own, with `--module` as its
  prefix.

A base module is also the scope in which name mangling checks the names it
generates for clashes. Name mangling pairs the name of every declaration with
its base module in an `Hs.Identifier`, and reports a clash only between names
of one base module. An `Hs.Identifier` does not say which module holds the
binding, because that depends on the binding category. A reference to a name of
the base module being generated prints bare. Every other reference prints
qualified, and the backend keeps it in a `DeclRef`: `RefLocal` holds the
`Hs.Identifier` of a name of another base module, and `RefExt` holds the
`Hs.ExtRef` of a name from outside the `hs-bindgen` run, such as a type of a
binding specification. `refModule` gives the module to import for either.
