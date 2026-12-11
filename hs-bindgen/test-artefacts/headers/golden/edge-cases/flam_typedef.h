// A struct with a flexible array member, used by value by two typedefs (so
// that neither is squashed). Users of the struct see the synonym for
// 'WithFlam', which has no instances.
// See the issue on the "Type not found" panic for a struct with a flexible
// array member used by value (#2404).
struct S { int n; int xs[]; };
typedef struct S T1;
typedef struct S T2;
