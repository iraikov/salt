;;; crunch-numvector-fix.scm
;;;
;;; Allows crunch-compiled procedures take SRFI-4 numeric vectors
;;; (s32vector, s64vector, f32vector, f64vector) as arguments.
;;;
;;; Usage: include this file in a module before its first (crunch ...)
;;; form.  It replaces the converters that crunch.h provides for these
;;; four vector types.  When a Scheme procedure calls a crunch procedure,
;;; the generated wrapper calls crunch_scheme_<t>vector() on each vector
;;; argument.  That converter builds a small C descriptor (a block holding
;;; the length, size, flags and a pointer to the elements).  The
;;; replacements here build the descriptor so that:
;;;  - the data pointer is correct.  In CHICKEN 6 a SRFI-4 vector is a
;;;    record of two slots, a type tag and a bytevector, and the elements
;;;    are in the bytevector of slot 1;
;;;  - the reference count starts at one.  After the call, the wrapper
;;;    calls crunch_unref(), which frees the descriptor.  It never frees
;;;    the elements, which stay in the Scheme heap.

(foreign-declare #<<EOC
#define CRUNCH_EMBEDDED
#include "crunch.h"

#define am_crunch_define_numvector(t, et)                                  \
static crunch_ ## t ## vector am_crunch_scheme_ ## t ## vector(C_word vec) { \
  C_word bv = C_block_item(vec, 1);                                          \
  crunch_ ## t ## vector v =                                                 \
    (crunch_ ## t ## vector)malloc(sizeof(crunch_ ## t ## vector_block));    \
  v->rc    = 1;                                                              \
  v->flags = CRUNCH_BLOCK;                                                   \
  v->size  = C_header_size(bv);                                              \
  v->len   = v->size / sizeof(et);                                           \
  v->data  = (et *)C_data_pointer(bv);                                       \
  return v;                                                                  \
}

am_crunch_define_numvector(s32, int32_t)
am_crunch_define_numvector(s64, int64_t)
am_crunch_define_numvector(f32, float)
am_crunch_define_numvector(f64, double)

#undef crunch_scheme_intvector
#define crunch_scheme_s32vector am_crunch_scheme_s32vector
#define crunch_scheme_s64vector am_crunch_scheme_s64vector
#define crunch_scheme_f32vector am_crunch_scheme_f32vector
#define crunch_scheme_f64vector am_crunch_scheme_f64vector
#ifdef C_SIXTY_FOUR
# define crunch_scheme_intvector am_crunch_scheme_s64vector
#else
# define crunch_scheme_intvector am_crunch_scheme_s32vector
#endif
EOC
)
