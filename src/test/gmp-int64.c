/* The GMP allocation functions are process-wide. Run this regression in
   its own process, installing the counters before initialising Prolog. */
#include <stdint.h>
#include <stdio.h>
#include <gmp.h>
#include <SWI-Prolog.h>

#ifdef __SANITIZE_ADDRESS__
const char *
__asan_default_options(void)
{ return "detect_leaks=0";		/* as pl-main.c */
}
#endif

static void *(*allocate)(size_t);
static void  (*deallocate)(void *, size_t);
static int live;

static void *
count_alloc(size_t bytes)
{ live++;
  return allocate(bytes);
}

static void
count_free(void *ptr, size_t bytes)
{ live--;
  deallocate(ptr, bytes);
}

int
main(int argc, char **argv)
{ void *(*resize)(void *, size_t, size_t);
  int64_t s;
  uint64_t u;

  mp_get_memory_functions(&allocate, &resize, &deallocate);
  mp_set_memory_functions(count_alloc, resize, count_free);
  if ( !PL_action(PL_GMP_SET_ALLOC_FUNCTIONS, 0) || !PL_initialise(argc, argv) )
    return 1;

  term_t t = PL_new_term_ref();
  int before = live;
  for(int i=0; i<100; i++)
  { if ( !PL_put_int64(t, -INT64_MAX) || !PL_get_int64(t, &s) ||
	 s != -INT64_MAX ||
	 !PL_put_uint64(t, UINT64_MAX) || !PL_get_uint64(t, &u) ||
	 u != UINT64_MAX )
      return 1;
  }
  int leaked = live-before;
  if ( leaked )
    fprintf(stderr, "64-bit integer conversions left %d GMP allocations\n", leaked);

  return PL_cleanup(0) != PL_CLEANUP_SUCCESS || leaked != 0;
}
