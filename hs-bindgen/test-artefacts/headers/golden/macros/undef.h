// Regression test for <https://github.com/well-typed/hs-bindgen/issues/1956>
#define T int
void foo (T x);
#undef T
