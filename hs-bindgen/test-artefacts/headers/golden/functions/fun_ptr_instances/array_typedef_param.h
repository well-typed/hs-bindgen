/* Array typedef parameters of function types */

typedef int T;
typedef T A[3];

// The instance head would apply the type family Elem to A: no instances
void a(void (*x)(A y));

// The instances are for the newtype F
typedef void F(A y);
