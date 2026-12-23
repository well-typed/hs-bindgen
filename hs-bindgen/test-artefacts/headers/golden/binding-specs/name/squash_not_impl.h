typedef struct pt { double x, y; } point;

struct rect {
  struct pt tl;
  point     br;
};
