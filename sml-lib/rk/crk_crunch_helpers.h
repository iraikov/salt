#pragma once

/* Small C helpers letting CRUNCH-compiled code (see crunch.scm's
   value->Crunch) unpack the same void**-closure convention
   crk_common.h's alloc_rhs_closure/update_closure_* builds, and write
   into a double array. CRUNCH's own (crunch memory) module has no
   pointer-cast operation, so a closure slot's real element type
   (double* or int*) cannot be recovered from a generic void* on the
   Scheme side without a C-level cast; and its pointer-index-set! does
   not link (a mismangled internal C symbol name), so writes go through
   set_double instead. */

double *get_double_ptr(void **clos, int i);
long get_int(void *p, int i);
void set_double(double *p, int i, double v);
