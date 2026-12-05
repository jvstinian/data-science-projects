# my_module.pyx
# cdef extern from "c_helper.h":
cdef extern from *:
    """
    // This raw C code is injected directly into the generated .c file.
    // It acts as a header-less declaration for the compiler.
    int c_add(int a, int b);
    """
    # Declare the functions exactly as they appear in your C-style header
    int c_add(int a, int b)
    # double pareto_cdf(struct ParetoDistParams params, double x)

cdef extern from "<pareto.h>":
    cdef struct ParetoDistParams:
        double scale
        double shape

    double pareto_cdf(ParetoDistParams params, double x)
    double pareto_mean(ParetoDistParams params)

def py_pareto_params(double scale, double shape):
    return ParetoDistParams(scale, shape)

def py_pareto_mean(ParetoDistParams params):
    """A Python-accessible wrapper for the C 'pareto_mean' function."""
    return pareto_mean(params)

def py_c_add(int a, int b):
    """A Python-accessible wrapper for the C 'add' function."""
    return c_add(a, b)

