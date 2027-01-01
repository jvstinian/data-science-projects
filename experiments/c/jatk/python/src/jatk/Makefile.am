# Define the Python extension target
# pyexec_LTLIBRARIES = statistics.la

# TODO: See comments in python/Makefile.am
# # Installs __init__.py into $(pythondir)/my_project/
# pkgpythondir = $(pythondir)/jatk
# pkgpython_PYTHON = __init__.py

# Installs _my_ext.so into $(pyexecdir)/my_package/
pkgpyexecdir = $(pyexecdir)/jatk
pkgpyexec_PYTHON = __init__.py
pkgpyexec_LTLIBRARIES = statistics.la

# Map Cython generated C files and other custom C files to the module
statistics_la_SOURCES = statistics.c c_helper.c

# Compilation and linking flags
statistics_la_CFLAGS = $(PYTHON_CFLAGS) -I$(JATK_TOP_SRCDIR)/statistics/include
# TODO: Move from LIBADD to LDADD.  UPDATE: In progress
statistics_la_LIBADD = $(JATK_TOP_BUILDDIR)/statistics/src/libjatkstatistics.la
statistics_la_LDFLAGS = -module -shared -avoid-version $(PYTHON_LIBS)

# Custom rule to compile .pyx into .c via Cython
SUFFIXES = .pyx .c

.pyx.c:
	$(CYTHON) --fast-fail -o $@ $<

# Ensure Cython output is cleaned up
EXTRA_DIST = statistics.pyx
CLEANFILES = statistics.c

# Fix extension output name so Python can read it (e.g., statistics.so)
# install-exec-hook:
# 	echo "NOTE (JS): Running install-exec-hook" && \
# 	cd $(DESTDIR)$(pyexecdir) && \
# 	mv -f statistics.so statistics$(PYTHON_EXT_SUFFIX) || true

