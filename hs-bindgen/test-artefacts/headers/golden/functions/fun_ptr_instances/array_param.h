/* Array parameters of nested function types */

typedef int T;

// TranslateTypes adjusts the array parameter y to a pointer
void a(void (*x)(T y[3]));

// The function types of x in a, b, c and d are nominally equal: they get one
// pair of instances
void b(void (*x)(T y[4]));
void c(void (*x)(T y[]));
void d(void (*x)(T *y));
