// This a regression test for issue #1956. Bindings for undef-ed macros failed
// to compile in the past. Now undefs are properly supported.
//
// <https://github.com/well-typed/hs-bindgen/issues/1956>
#define T int
void foo (T x);
#undef T
