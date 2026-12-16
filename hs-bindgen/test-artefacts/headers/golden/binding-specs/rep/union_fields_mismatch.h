#include <stdint.h>

union addr {
  uint64_t as_int;
  uint8_t  as_bytes[8];
};
