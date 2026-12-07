# Introduction

This is a data feed to retrieve and extract SEC Edgar data
from the SEC Edgar historical company submission and fact zipfiles
and load the data to a PostgreSQL instance.

# Python Dependencies

In addition to the Python standard library, we use

* `alembic` and
* `sqlalchemy`

to manage the data model used in the database.

# Scratch Work

The JSON files within `submissions.zip` and `companyfacts.zip` files
appear to have some redundant information.
We are currently using the `SECEdgar-Scratch.ipynb` notebook to
inspect these files to arrive at a suitable data model.

