// The layout of these types is the same on all 64-bit platforms: the C compiler
// of the host checks the assertions when it compiles the fixture.

// --- All assertions ---

struct regular { char c; double d; int *p; int a[3]; };

union number { char c; double d; };

enum color { RED, GREEN, BLUE };

struct __attribute__((packed)) packed { char c; double d; };

struct with_regular { char c; struct regular r; };

// --- Fields without a size, or without a name ---

struct bitfields { unsigned a : 3; unsigned b : 5; int c; };

struct flexible { int len; char data[]; };

struct indirect {
  int x;
  struct {
    int y;
    union { int i; float f; };
  };
  struct { int z; } named;
};

// --- Names of types ---

typedef struct { int x; } only_typedef;

typedef struct same_name { int x; } same_name;

typedef struct tag { int x; } other_name;

// The typedef raises the alignment, and the bindings use that of the typedef.
typedef struct { int x; } aligned_typedef __attribute__((aligned(16)));

typedef struct aligned_tag { int x; } aligned_other_name __attribute__((aligned(16)));

// The typedef lowers the alignment, but the bindings do not: we skip the
// assertion.
typedef struct { int x; } lowered_typedef __attribute__((aligned(2)));

typedef const struct { int x; } const_typedef;

// --- Deprecated declarations: the assertions do not warn ---

struct __attribute__((deprecated)) deprecated_struct { int x; };

struct deprecated_field { int x __attribute__((deprecated)); };

// --- Names that are also macros: we skip the assertions ---

struct macro_type { int x; };
#define macro_type 1

struct macro_field { int kept; int skipped; };
#define skipped 2

// --- The assertions precede the wrappers ---

int total(struct regular *r);
