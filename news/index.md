# Changelog

## hydroSWAT 0.1.1

- [`change_parameter()`](https://fernandezpalomino.github.io/hydroSWAT/reference/change_parameter.md)
  with `.pcp` wrote a station’s series into another station’s column
  whenever its subbasin number did not match its position in the file,
  permuting the whole file and not only the corrected subbasins. Results
  obtained with 0.1.0 using precipitation correction are affected.
- Fixed a failure when a core received a single row of parameters.
- An interrupted evaluation no longer leaves the project holding the
  parameters it wrote.
- An incomplete restore from `Backup` now stops instead of continuing.

## hydroSWAT 0.1.0

- Initial public release of **hydroSWAT**.
- Multi-objective calibration using the NSGA-II evolutionary algorithm.
- Full parallel execution support.
- Tools for:
  - Climate data preparation
  - SWAT model execution
  - Performance evaluation (20+ hydrological metrics)
  - Post-processing at HRU, subbasin, and river-reach levels
- Includes a complete step-by-step calibration workflow vignette.
