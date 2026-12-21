// Each declaration yields one parse result, returned by the traversal of its
// semantic parent (see 'Test.HsBindgen.Unit.Frontend').

// Tags defined in a variable or function declaration
struct s { int x; } v;
struct t { int x; } f(void);
struct { int x; } anon_v;
enum e { E1, E2 } ev;
union { int a; float b; } uv;
// Prototype scope: in a function's parameter list
void g(struct u { int x; } *p);
// Prototype scope: in a function pointer type
void (*fp)(struct w { int x; } *);
// Prototype scope: in a function pointer parameter of a function
void h(void (*cb)(struct z { int a; } *));

// Nested declarations of a tag defined in a variable declaration
struct s2 { struct { int a; } in; } v2;
struct s3 { struct { long double a; } in; } v3;

// Cursor kinds that the variable or function parser does not expect
_Alignas(16) extern int aligned_var;
extern int gnu_aligned_var __attribute__((aligned(16)));
__attribute__((aligned(16))) void gnu_aligned_fun(void);
void ge(enum pe { P1, P2 } x);

// Attributes that the variable or function parser skips
extern int deprecated_var __attribute__((deprecated));
__attribute__((noreturn)) void noreturn_fun(void);
__attribute__((nonnull)) void nonnull_fun(int *p);
__attribute__((format(printf, 1, 2))) int fmt_fun(const char *f, ...);
__attribute__((malloc)) void *malloc_fun(int n);
__attribute__((cold)) void cold_fun(void);
__attribute__((availability(macos,introduced=10.5))) extern int avail_var;
extern int swift_var __attribute__((swift_private));

// A struct in the return type of a function and in its parameter list
struct rs { int x; } gr(struct ps { int y; } *p);
