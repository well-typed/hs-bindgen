// The users of an unusable declaration that need its shape, directly or
// transitively, cannot be selected; each reports its unusable transitive
// dependencies.

// Unusable: long double is not supported.
struct unsupported { long double x; };

// Fails to mangle: the type of its field has no Haskell name.
struct direct { struct unsupported x; };

// Fails instance resolution: the instances of its field type are unknown.
struct indirect { struct direct x; };

// Fails instance resolution, like 'struct indirect'; the typedef is squashed.
typedef struct squashed { struct direct x; } squashed;

// Fails instance resolution: its field type refers to the squash target.
struct via_squashed { squashed x; };

// Needs the name of its field type only; not selected, because its transitive
// dependencies are unusable.
struct by_pointer { struct indirect *p; };
