AC_PREREQ([2.62])
# Include JATK_VERSION
m4_include([../m4/jatk_version.m4])
AC_INIT([statistics], JATK_VERSION, [jvstinian@gmail.com])

# Allow JATK_TOP_SRCDIR to be substituted into Makefiles (and survive config.status re-runs)
AC_ARG_VAR([JATK_TOP_SRCDIR],   [Path to parent JATK source directory])
AC_ARG_VAR([JATK_TOP_BUILDDIR], [Path to parent JATK build directory])

# Optional fallback if statistics is ever configured standalone outside the JATK project
: "${JATK_TOP_SRCDIR:=$(cd "$srcdir/.." && pwd)}"
: "${JATK_TOP_BUILDDIR:=$(cd .. && pwd)}"

# Supress warnings about code in subdirectories
AC_CONFIG_SRCDIR([src/statistics.c])
AM_INIT_AUTOMAKE([-Wall -Werror foreign tar-ustar])

# Checks for programs.
AC_PROG_CC
AC_LANG([C])
AC_PROG_INSTALL
AM_PROG_AR

LT_PREREQ([2.2])
LT_INIT

# AC_CONFIG_HEADERS([config.h])
AC_CONFIG_MACRO_DIRS([m4])

# Checks for libraries.
AC_CHECK_LIB([m], [cos])
# AC_CHECK_LIB([pthread], [pthread_create])
# AC_CHECK_LIB([rt], [clock_gettime])
AC_CHECK_LIB([lapack], [main])

# Checks for header files.
AC_CHECK_HEADERS([limits.h stdint.h stdlib.h string.h unistd.h])

# # Checks for libraries.
# #AC_SEARCH_LIBS([pthread_create], [pthread])

# Checks for typedefs, structures, and compiler characteristics.
# AC_CHECK_HEADER_STDBOOL
AC_TYPE_SIZE_T
AC_TYPE_UINT8_T
AC_TYPE_UINT16_T
# AC_TYPE_UINT32_T
# AC_TYPE_UINT64_T
# AC_TYPE_INT64_T
# AC_CHECK_TYPES([ptrdiff_t])

# Checks for library functions.
AC_FUNC_MALLOC
# AC_CHECK_FUNCS([bzero clock_gettime fesetround gethostbyname gettimeofday memset modf pow select socket sqrt strerror strspn])

PKG_CHECK_MODULES([CHECK], [check])
AC_SUBST([CHECK_CFLAGS])
AC_SUBST([CHECK_LIBS])

PKG_CHECK_MODULES([LAPACK], [lapack])
# 
# PKG_CHECK_MODULES([MYSQL], [mysqlclient])

AC_CONFIG_FILES([Makefile
    include/Makefile
    src/Makefile
    tests/Makefile
    jatkstatistics.pc ])
AC_OUTPUT

echo \
"-------------------------------------------------

 ${PACKAGE_NAME} Version ${PACKAGE_VERSION}

 Prefix: '${prefix}'.
 Compiler: '${CC} ${CFLAGS}'
 CFLAGS: '${CFLAGS}'
 LDFLAGS: '${LDFLAGS}'
 Libs: '${LIBS}'
 JATK_TOP_SRCDIR: '${JATK_TOP_SRCDIR}'
 JATK_TOP_BUILDDIR: '${JATK_TOP_BUILDDIR}'

 Now type 'make @<:@<target>@:>@'
   where the optional <target> is:
     all                - build all binaries
     install            - install everything

--------------------------------------------------"
