// Historically, the translation of @void@ was context-dependent. The
// translation is now context independent (see issue #1968).
//
// * <https://github.com/well-typed/hs-bindgen/issues/1968>
//
// To test that we translate @void@ consistently and correctly, we test
// @void@ in multiple contexts.
//
// There are variations of @void@ that we test, including ...
//
// * pointers to @void@ types.
// * const-qualified @void@ types.
// * @void@ types behind typedef sugar.
// * @void@ types behind macro type sugar
//
// And we use these @void@ types in various scenarios, including ...
//
// * in function arguments.
// * in function results.
// * in global variables.

             void   foo  (      void *);
             void * bar  (      void *);
       const void   baz  (const void *);
       const void * quux (const void *);
extern       void * glob;
extern const void * cglob;

typedef void A;

            A   a_foo  (      A *);
            A * a_bar  (      A *);
      const A   a_baz  (const A *);
      const A * a_quux (const A *);
extern       A * a_glob;
extern const A * a_cglob;

typedef const void B;

             B   b_foo  (      B *);
             B * b_bar  (      B *);
       const B   b_baz  (const B *);
       const B * b_quux (const B *);
extern       B * b_glob;
extern const B * b_cglob;

typedef A C;

             C   c_foo  (      C *);
             C * c_bar  (      C *);
       const C   c_baz  (const C *);
       const C * c_quux (const C *);
extern       C * c_glob;
extern const C * c_cglob;

typedef const A D;

             D   d_foo  (      D *);
             D * d_bar  (      D *);
       const D   d_baz  (const D *);
       const D * d_quux (const D *);
extern       D * d_glob;
extern const D * d_cglob;

typedef B E;

             E   e_foo  (      E *);
             E * e_bar  (      E *);
       const E   e_baz  (const E *);
       const E * e_quux (const E *);
extern       E * e_glob;
extern const E * e_cglob;

typedef const B F;

             F   f_foo  (      F *);
             F * f_bar  (      F *);
       const F   f_baz  (const F *);
       const F * f_quux (const F *);
extern       F * f_glob;
extern const F * f_cglob;

#define G void

             G   g_foo  (      G *);
             G * g_bar  (      G *);
       const G   g_baz  (const G *);
       const G * g_quux (const G *);
extern       G * g_glob;
extern const G * g_cglob;
