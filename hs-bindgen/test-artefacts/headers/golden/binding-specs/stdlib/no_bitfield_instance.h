/* Bit-fields whose type has no `Bitfield` instance. The stdlib binding spec
 * maps time_t to CTime, which has ReadRaw, WriteRaw, StaticSize and Storable,
 * but not Bitfield. */
#include <time.h>

/* A typedef of time_t inherits the missing instance */
typedef time_t Baz;

struct S { time_t a : 3; Baz b : 4; unsigned int c : 5; };
union  U { time_t a : 3; time_t d; unsigned int c : 5; };

/* Indirect fields: the outer accessors compose those of the anonymous member */
struct SA  { int x; union  { time_t a : 3; int y; }; };
union  UA  { int x; struct { time_t a : 3; int y; }; };
struct SUS { int x; union  { int y; struct { time_t a : 3; }; }; };

/* A struct embedding S by value */
struct T { struct S s; };

/* A union field whose type lacks Storable: S lacks it, because of its
 * bit-fields */
union W { struct S s; int i; };
