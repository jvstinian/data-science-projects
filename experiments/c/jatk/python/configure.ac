AC_PREREQ([2.62])
# Include JATK_VERSION
m4_include([../m4/jatk_version.m4])
AC_INIT([jatk-cython], JATK_VERSION, [jvstinian@gmail.com])

# Allow JATK_TOP_SRCDIR to be substituted into Makefiles (and survive config.status re-runs)
AC_ARG_VAR([JATK_TOP_SRCDIR],   [Path to parent JATK source directory])
AC_ARG_VAR([JATK_TOP_BUILDDIR], [Path to parent JATK build directory])

# Optional fallback if statistics is ever configured standalone outside the JATK project
: "${JATK_TOP_SRCDIR:=$(cd "$srcdir/.." && pwd)}"
: "${JATK_TOP_BUILDDIR:=$(cd .. && pwd)}"

AM_INIT_AUTOMAKE([-Wall -Werror foreign])

AC_PROG_CC
AM_PROG_AR

# Initialize Libtool (required for building Python extensions/modules)
LT_INIT([disable-static])

# Check for Python and its development headers
AM_PATH_PYTHON([3.12])

# Verify Python 'build' package is available to generate wheels
AC_MSG_CHECKING([for Python build module])
AS_IF([$PYTHON -c "import build" 2>/dev/null], [
    AC_MSG_RESULT([yes])
], [
    AC_MSG_RESULT([no])
    AC_MSG_ERROR([Python 'build' package not found. Run: pip install build])
])

AC_CHECK_PROG([CYTHON], [cython], [cython])

AS_IF([test "x$CYTHON" = "x"], [
    AC_MSG_ERROR([cython compiler not found])
])

# Retrieve Python compilation and linking flags
# (Alternatively, use pkg-config if your Python distro supports it)
AC_SUBST([PYTHON_CFLAGS], [`$PYTHON -c "from sysconfig import get_config_var; print('-I' + get_config_var('INCLUDEPY'))"`])
AC_SUBST([PYTHON_LIBS], [`$PYTHON -c "from sysconfig import get_config_var; print(get_config_var('BLDLIBRARY'))"`])
AC_SUBST([PYTHON_EXT_SUFFIX], [`$PYTHON -c "from sysconfig import get_config_var; print(get_config_var('EXT_SUFFIX'))"`])

AC_CONFIG_FILES([
    Makefile
    src/Makefile
    src/jatk/Makefile
])

AC_CONFIG_LINKS([
    pyproject.toml:pyproject.toml
])

AC_OUTPUT


echo \
"-------------------------------------------------
 CYTHONFLAGS: ${CYTHONFLAGS}
--------------------------------------------------"

