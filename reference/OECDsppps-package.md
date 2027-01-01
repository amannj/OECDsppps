# OECDsppps: Estimate and Validate Subnational Purchasing Power Parities

A workflow for producing subnational purchasing power parities (PPPs)
from the price microdata behind consumer price indices, with validation
at each stage. Checks item-level prices, expenditure weights and
missing-price patterns, including the gap pattern test of von Auer
(2026)
<https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf>.
Estimates parities for basic headings with the country-product-dummy
method of Summers (1973)
[doi:10.1111/j.1475-4991.1973.tb00870.x](https://doi.org/10.1111/j.1475-4991.1973.tb00870.x)
and aggregates them with the Laspeyres, Paasche, Fisher and
Gini-Elteto-Koves-Szulc (GEKS) indices described in World Bank (2013)
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
. The functions for item-level prices also run directly on database
tables, for example for scanner data.

## See also

Useful links:

- <https://github.com/amannj/OECDsppps>

- <https://amannj.github.io/OECDsppps/>

- Report bugs at <https://github.com/amannj/OECDsppps/issues>

## Author

**Maintainer**: Juergen Amann <amannj.work@gmail.com>

Authors:

- Juergen Amann <amannj.work@gmail.com>

Other contributors:

- Marek Šedivý \[contributor\]
