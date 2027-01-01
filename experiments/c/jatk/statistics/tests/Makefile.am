AM_CFLAGS = -std=c99 -I$(top_srcdir)/include
# AM_CFLAGS = -std=c99 -I$(top_srcdir)/include -I$(JATK_TOP_SRCDIR)/vendor @LAPACK_CFLAGS@

check_PROGRAMS = test_lm

TESTS = $(check_PROGRAMS)

test_lm_SOURCES = test_lm.c
test_lm_CFLAGS = $(AM_CFLAGS) @CHECK_CFLAGS@
test_lm_LDFLAGS = @CHECK_LIBS@
test_lm_LDADD = $(top_srcdir)/src/libjatkstatistics.la 
