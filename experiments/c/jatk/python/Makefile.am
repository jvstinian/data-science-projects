SUBDIRS = src

.PHONY: wheel

# Directory for pip metadata
distinfodir = $(pyexecdir)/jatk_py-$(PACKAGE_VERSION).dist-info

# Minimal files for pip show
distinfo_DATA = \
	jatk_py-$(PACKAGE_VERSION).dist-info/METADATA \
	jatk_py-$(PACKAGE_VERSION).dist-info/top_level.txt

# Generate .dist-info in $(builddir) without touching $(srcdir)
$(distinfo_DATA): $(srcdir)/pyproject.toml
	$(PYTHON) -c "import setuptools.build_meta as m; m.prepare_metadata_for_build_wheel('.')"

# EXTRA_DIST = setup.py pyproject.toml
EXTRA_DIST = pyproject.toml

# The wheel target depends on 'all' (which forces src/ to compile my_module.so first)
wheel: all
	$(PYTHON) -m build --wheel --no-isolation

# Possibly replace . by $(builddir) in the following
# --config-settings="--build-option=egg_info"
# --config-settings="--build-option=--egg-base=$(abs_builddir)"
# TODO: Consider an alternative in which we disable the following,
#       remove the egg_info adjustment from pyproject.toml,
#       and instead use pkgpython_PYTHON in src/jatk/Makefile.am
# install-exec-local:
# 	$(PYTHON) -m pip install --no-build-isolation --no-deps \
# 		--prefix=$(DESTDIR)$(prefix) \
# 		$(srcdir)

CLEANFILES = $(distinfo_DATA)

# Clean up Python build artifacts on 'make clean'
clean-local:
	rm -rf dist/ build/ *.egg-info/
	rm -rf jatk_py-$(PACKAGE_VERSION).dist-info

