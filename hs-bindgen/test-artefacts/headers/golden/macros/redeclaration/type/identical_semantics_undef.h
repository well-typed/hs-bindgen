// Two _semantically_ identical declarations of the same macro T, but with an
// undef in between.
#define T int
void foo (T x);
#undef T
#define T int
void bar (T x);
