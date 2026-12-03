// A struct with a flexible array member, used by value by a const global.
// Users of the struct see the synonym for 'WithFlam', which has no instances,
// so the global gets no getter. See issue #2404.
struct S { int n; int xs[]; };
extern const struct S g;
