// Two identical declarations of the same macro, but with an undef in between
// This should _NOT_ result in any error or warnings.
#define A 5
#undef A
#define A 5
