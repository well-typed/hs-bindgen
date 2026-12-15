/* Functions passing values by value whose types lack the instances that
 * serialising them needs: we do not generate bindings for these functions.
 */

#include <time.h>

/* An opaque struct has no instances */
struct opaque;

struct opaque opaque_res(void);
void opaque_arg(struct opaque x);

/* Users of a struct with a flexible array member see a synonym for
 * 'WithFlam', which has no instances
 */
struct flam {
  int len;
  int data[];
};

struct flam flam_res(void);
void flam_arg(struct flam x);

/* 'struct tm' of the standard library binding specification is read-only: it
 * has 'ReadRaw', but no 'WriteRaw', so we can return it, but not pass it
 */
struct tm tm_res(void);
void tm_arg(struct tm x);

/* A complete struct has the instances */
struct complete {
  int x;
};

struct complete complete_res(void);
void complete_arg(struct complete x);
