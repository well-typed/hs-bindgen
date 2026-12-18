/** @file
 * Structs with a block field
 *
 * A block is a pointer, so these structs get the instances of a struct with a
 * pointer field, and can be passed by value.
 */

typedef void (^B)(int);

// Block field of a typedef'd block type
struct S { B b; int x; };

// Block field of a block type without a typedef
struct T { void (^b)(int); int x; };

void f(struct S s);
struct T g(void);
