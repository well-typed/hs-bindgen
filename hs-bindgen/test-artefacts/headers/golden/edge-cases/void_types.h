// Historically, the translation of @void@ was context-dependent. The
// translation is now context independent (see issuees #1968 and #2361).
//
// * <https://github.com/well-typed/hs-bindgen/issues/1968>
// * <https://github.com/well-typed/hs-bindgen/issues/2361>
//
// To check that we translate @void@ consistently and correctly, we test
// @void@ in multiple contexts.
//
// There are variations of @void@ that we use, including ...
//
// * pointers to @void@ types.
// * const-qualified @void@ types.
// * @void@ types behind typedef sugar.
// * @void@ types behind macro type sugar.
// * combinations of the above.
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
extern       void   xyzzy;
extern       void * shme;
extern const void   fnord;
extern const void * wibble;

typedef void A;

             A   a_foo  (      A *);
             A * a_bar  (      A *);
       const A   a_baz  (const A *);
       const A * a_quux (const A *);
extern       A   a_xyzzy;
extern       A * a_shme;
extern const A   a_fnord;
extern const A * a_wibble;

typedef const void B;

             B   b_foo  (      B *);
             B * b_bar  (      B *);
       const B   b_baz  (const B *);
       const B * b_quux (const B *);
extern       B   b_xyzzy;
extern       B * b_shme;
extern const B   b_fnord;
extern const B * b_wibble;

typedef A C;

             C   c_foo  (      C *);
             C * c_bar  (      C *);
       const C   c_baz  (const C *);
       const C * c_quux (const C *);
extern       C   c_xyzzy;
extern       C * c_shme;
extern const C   c_fnord;
extern const C * c_wibble;

typedef const A D;

             D   d_foo  (      D *);
             D * d_bar  (      D *);
       const D   d_baz  (const D *);
       const D * d_quux (const D *);
extern       D   d_xyzzy;
extern       D * d_shme;
extern const D   d_fnord;
extern const D * d_wibble;

typedef B E;

             E   e_foo  (      E *);
             E * e_bar  (      E *);
       const E   e_baz  (const E *);
       const E * e_quux (const E *);
extern       E   e_xyzzy;
extern       E * e_shme;
extern const E   e_fnord;
extern const E * e_wibble;

typedef const B F;

             F   f_foo  (      F *);
             F * f_bar  (      F *);
       const F   f_baz  (const F *);
       const F * f_quux (const F *);
extern       F   f_xyzzy;
extern       F * f_shme;
extern const F   f_fnord;
extern const F * f_wibble;

#define G void

             G   g_foo  (      G *);
             G * g_bar  (      G *);
       const G   g_baz  (const G *);
       const G * g_quux (const G *);
extern       G   g_xyzzy;
extern       G * g_shme;
extern const G   g_fnord;
extern const G * g_wibble;
