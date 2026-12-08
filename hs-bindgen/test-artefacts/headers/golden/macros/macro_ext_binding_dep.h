// A typedef that is replaced by an external binding spec
typedef int A;

// A type-macro whose body references A. Its var slot should resolve to
// RefExt ext after the ResolveBindingSpecs pass.
#define B A

void use_b(B x);
