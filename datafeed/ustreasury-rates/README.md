# Introduction

This data feed retrieves US Treasury interest rate data
from the US Treasury API, and persists the data to a
PostgreSQL instance.

# Python Dependencies

In addition to the Python standard library, we use

- `alembic` and
- `sqlalchemy`

to manage the data model used in the database.

# Database Setup

We set up a user `finadmin` and database `ustreasury`.
The following statements can be used to configure the
PostgreSQL instance:

```
CREATE USER finadmin;
CREATE DATABASE ustreasury;
GRANT ALL PRIVILEGES ON DATABASE ustreasury TO finadmin;
ALTER USER finadmin WITH PASSWORD '***';
ALTER DATABASE ustreasury OWNER TO finadmin;
```

PostgreSQL might need to be restarted for the password to take effect.

# Scratch Work

Preliminary work was performed in the notebooks
`experiments/notebooks-rl/USTreasuryAPI.ipynb`
and
`experiments/notebooks-rl/USTreasuryYieldCurve.ipynb`.

# References

* [Daily Treasury Rates](https://home.treasury.gov/resource-center/data-chart-center/interest-rates/TextView?type=daily_treasury_yield_curve&field_tdr_date_value=2026)
