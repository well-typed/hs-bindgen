// An unnamed struct or union nested in a tagged struct that is defined in an
// extern variable or a function declaration. Only the tag defined directly in
// the variable or function must be named; the nested one is named after its
// use site, as usual.
extern struct var_field { struct { int a; } in; } v_field;
extern struct var_anon { union { int b; float c; }; } v_anon;
struct fun_field { struct { int d; } in; } f_field(void);
struct fun_anon { struct { int e; }; int k; } f_anon(int x);
