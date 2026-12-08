// Two _different_ declarations of the same macro, but with an undef in between
// This should result in a warning
#define A 1
#undef A
#define A 2
