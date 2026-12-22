/* Array typedef parameters of function types */

// TODO <https://github.com/well-typed/hs-bindgen/issues/2460>: Reduce @Elem@ of
// an array typedef (or an external array type).

typedef int T;
typedef T A[3];

// The instance head would apply the type family Elem to A: no instances
void a(void (*x)(A y));

// The instances are for the newtype F
typedef void F(A y);
