#ifndef INC_STATS_PARETO_H
#define INC_STATS_PARETO_H

struct ParetoDistParams {
    double scale;
    double shape;
};

double pareto_cdf(struct ParetoDistParams params, double x);
double pareto_mean(struct ParetoDistParams params);

#endif
