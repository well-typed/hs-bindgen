// A variation of ./void_types.h that uses external binding specifications.

             void   foo  (      void *);
             void * bar  (      void *);
       const void   baz  (const void *);
       const void * quux (const void *);
extern       void   xyzzy;
extern       void * shme;
extern const void   fnord;
extern const void * wibble;

typedef void A; // external binding

             A   a_foo  (      A *);
             A * a_bar  (      A *);
       const A   a_baz  (const A *);
       const A * a_quux (const A *);
extern       A   a_xyzzy;
extern       A * a_shme;
extern const A   a_fnord;
extern const A * a_wibble;

typedef A B; // no external binding

             B   b_foo  (      B *);
             B * b_bar  (      B *);
       const B   b_baz  (const B *);
       const B * b_quux (const B *);
extern       B   b_xyzzy;
extern       B * b_shme;
extern const B   b_fnord;
extern const B * b_wibble;
