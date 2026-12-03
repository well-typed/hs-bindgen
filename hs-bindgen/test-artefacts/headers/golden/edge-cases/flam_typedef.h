// A struct with a flexible array member, used by value by two typedefs (so
// that neither is squashed). Users of the struct see the synonym for
// 'WithFlam', which has no instances. See issue #2404.
struct S { int n; int xs[]; };
typedef struct S T1;
typedef struct S T2;
