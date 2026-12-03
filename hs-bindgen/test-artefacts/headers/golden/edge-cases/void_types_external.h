// A variation of ./void_types.h that uses external binding specifications.

             void   foo  (      void *);
             void * bar  (      void *);
       const void   baz  (const void *);
       const void * quux (const void *);
extern       void * glob;
extern const void * cglob;

typedef void A; // external binding

            A   a_foo  (      A *);
            A * a_bar  (      A *);
      const A   a_baz  (const A *);
      const A * a_quux (const A *);
extern       A * a_glob;
extern const A * a_cglob;

typedef A B; // no external binding

             B   b_foo  (      B *);
             B * b_bar  (      B *);
       const B   b_baz  (const B *);
       const B * b_quux (const B *);
extern       B * b_glob;
extern const B * b_cglob;
