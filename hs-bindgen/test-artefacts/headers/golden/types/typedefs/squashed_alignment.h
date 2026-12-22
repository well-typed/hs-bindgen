// An attribute can give a typedef another alignment than its underlying type.
// We squash all typedefs below; the Haskell type gets the larger alignment.

// --- The typedef has the larger alignment. ---

// Unnamed target
typedef struct { int a; } raised_struct __attribute__((aligned(16)));
typedef union  { int a; } raised_union  __attribute__((aligned(16)));
typedef enum   { RAISED } raised_enum   __attribute__((aligned(16)));

// Target with the name of the typedef, and with another use
typedef struct same_name { int a; } same_name __attribute__((aligned(16)));
void use_same_name(struct same_name *x);

// Target with another name, and without other uses
typedef struct other_name { int a; } other_name_t __attribute__((aligned(16)));

// Target with a flexible array member
typedef struct { int len; char data[]; } raised_flam __attribute__((aligned(16)));

// --- The target has the larger alignment. ---

// Unnamed target
typedef struct { int a; } lowered_struct __attribute__((aligned(2)));

// Target with the name of the typedef, and with another use, which assumes the
// alignment of the target
typedef struct lowered_same_name { int a; } lowered_same_name __attribute__((aligned(2)));
void use_lowered_same_name(struct lowered_same_name *x);
