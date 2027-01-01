ACLOCAL_AMFLAGS = -I m4 

pkgconfigdir = $(libdir)/pkgconfig
pkgconfig_DATA = libjatkutils.pc

# dist_man_MANS = man/utils.3

pkgincludedir=$(includedir)/jatk/utils

AM_CFLAGS = -std=c99

pkginclude_HEADERS = string_parse.h df.h utils.h

bin_PROGRAMS = file-example
lib_LIBRARIES = libjatkutils.a
check_PROGRAMS = test_env

# file_example_SOURCES = file_example.c
# include_HEADERS = utils.h
libjatkutils_a_SOURCES = string_parse.c df.c utils.c

# Change the following to "dist_check_" when ready to avoid installing the file
dist_check_DATA = example.txt

file_example_SOURCES = string_parse.c df.c file_example.c
file_example_CFLAGS = -DTEST_DATA_DIR=\"$(srcdir)/data/\"

test_env_SOURCES = test_env.c
test_env_CFLAGS = @CHECK_CFLAGS@
test_env_LDFLAGS = @CHECK_LIBS@
