## Submission

This is an update of the package (0.5.6, published on 2026-12-22). It fixes
the test failure reported on the CRAN check results for all flavors
('test-simulate.R': "simulate errors informatively for unregistered derived
custom units"), which needs fixing before 2027-01-12.

The failure was caused by a change in units 1.1-0 (current CRAN version
1.1-2): units installed with units::install_unit() now convert to themselves
instead of failing, so compphysiol 0.5.6 no longer recognised them as custom
units. Custom units are now detected independently of this behaviour.

This update also declares the minimum version of units that compphysiol
requires (>= 1.0-0).

The short interval since the last update is due to this fix.

## Test environments

* local macOS (aarch64-apple-darwin20), R 4.5.2, units 1.1-1 and 1.1-2 from
  CRAN
* GitHub Actions: macOS-latest (release), windows-latest (release),
  ubuntu-latest (devel, release, oldrel-1), with units from CRAN, from GitHub,
  and at the minimum version 1.0-0
* win-builder: Windows Server 2022, R-devel

## R CMD check results

0 errors | 0 warnings | 1 note

* Days since last update: this update fixes the check failures described
  above.

  The ORCID URLs in the documentation return status 403 to automated requests;
  they are valid.
