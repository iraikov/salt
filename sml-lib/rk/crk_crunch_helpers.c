#include "crk_crunch_helpers.h"

double *get_double_ptr(void **clos, int i)
{
  return (double *) clos[i];
}

long get_int(void *p, int i)
{
  return (long) ((int *) p)[i];
}

void set_double(double *p, int i, double v)
{
  p[i] = v;
}
