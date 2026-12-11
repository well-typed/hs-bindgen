// The users of an unusable declaration that contain it by value, directly or
// transitively, are unusable; each reports its unusable transitive
// dependencies.

// Unusable: long double is not supported.
struct unsupported { long double x; };

// Fails to mangle: the type of its field has no Haskell name.
struct direct { struct unsupported x; };

// Fails instance resolution: the instances of its field type are unknown.
struct indirect { struct direct x; };

// Contains a pointer only; still unusable, because its field type is.
struct by_pointer { struct indirect *p; };
