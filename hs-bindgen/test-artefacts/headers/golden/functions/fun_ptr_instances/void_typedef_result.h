/* Function types with a typedef of void as result type get instances */

typedef void V;
typedef int T;

// g is bound, and its nested function type gets instances
void g(V (*x)(void));

// Typedef of a function type: F is bound, and gets instances
typedef V F(void);

// Function type nested in function type: gets instances
void k(V (*x)(void (*y)(T)));
