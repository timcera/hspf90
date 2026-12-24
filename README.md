Hydrological Simulation Program - FORTRAN90 (HSPF90)
====================================================

The Hydrological Simulation Program - FORTRAN90 (HSPF90) is a set of computer
codes that can simulate the hydrologic, and associated water quality processes
on pervious and impervious land surfaces and in streams and well-mixed
impoundments.

HSPF90 is based on Hydrological Simulation Program - FORTRAN (HSPF). The HSPF
manual included in this distribution discusses the structure of the system, and
presents a detailed discussion of the algorithms used to simulate various water
quantity and quality processes. It also contains all of the information
necessary to develop input files for applying the program, including
descriptions of program options, parameter definitions, and detailed input
formatting data. The original version of this report was submitted in
fulfillment of Grant No. R804971-01 by Hydrocomp, Inc., under the sponsorship
of the U.S. Environmental Protection Agency. That work was completed in January
1980.

Extensive revisions, modifications, and corrections to the original report and
the HSPF code were performed by Anderson-Nichols and Co. under Contract No.
68-03-2895, also sponsored by the U.S. EPA. That work was completed in January
1981. Versions 7 and 8 of HSPF and the corresponding documents were prepared by
Linsley, Kraeger Associates, Ltd. and Anderson-Nichols & Co., Inc. under
Contract No. 68-01-6207 (the HSPF maintenance and user-support activities)
directed by the U.S. EPA laboratory in Athens, GA.

The HSPF User’s Manuals for Versions 10, 11, and 12 were prepared by AQUA TERRA
Consultants of Mountain View, CA, incorporating code modifications,
corrections, and documentation of algorithm enhancements sponsored by the U.S.
Geological Survey, the U.S. EPA Chesapeake Bay Program, the U.S. Army Corps of
Engineers, the South Florida Water Management District, the Minnesota Pollution
Control Agency, and the U.S. EPA Athens National Exposure Research Laboratory.
The Version 12 manual and code were prepared under sponsorship of the EPA under
Contract No. 68-C-98-010.

HSPF90 version 1.0.0 is based on HSPF version 12.5.2.2.  Initial work consisted
of moving to Fortran free format, linting and reformatting the code, creation
of a 'cmake' build system, and development of an automated 'ctest' framework.

Library sources not needed by the `hspf90`, `wdimex`, and `wdmrx` executables
are archived in `unused_by_hspf90` subdirectories and excluded from the build.
The selection is conservative at the source-file level: a file may still
contain unused routines when other routines in it are needed.

Explicit numeric kinds use named constants from `iso_fortran_env`. The
`selected_int_kind(2)`, `(4)`, and `(8)` declarations correspond to `INT8`,
`INT16`, and `INT32`, respectively, on the supported build. Declarations that
use the default integer or real kind are unchanged.

Scratch-state modules share one private named COMMON block so their views retain
the original overlapping storage without requiring every consumer to load all
view definitions. The `*_STORAGE.INC` files define the shared offsets; changes
must preserve those offsets and aliases across all views. Prefer the individual
view modules and `hspf_scratch_base` to the larger `hspf_scratch_state`
compatibility module in new code. When combining these modules, import each
local variable name from only one module: corresponding variables may be
distinct Fortran entities even though they share storage.

## Releases

GitHub provides source ZIP and tarball downloads for each release. Binary
packages are built with CPack: DEB and RPM for Linux x86-64, ZIP for macOS
15 on Apple silicon, and ZIP and an NSIS installer for Windows x86-64. Linux
packages are built on Ubuntu 24.04 and depend on compatible system libraries;
check their package metadata before installing on another distribution.
macOS packages are ad-hoc signed but not notarized; Windows installers are not
code-signed. HSPF90 locates `hspfmsg.wdm` relative to the installed
executable; `HSPF_PATH_PREFIX` or `CONDA_PREFIX` can override that location.

A push to `main` builds and tests the packages, then publishes them under the
`v` tag corresponding to `VERSION`. The release workflow can also be run
manually on `main`. Before building, it checks that an existing tag points to
the exact commit being built; otherwise the workflow fails and the version must
be changed. This prevents binaries from a later commit being attached to an
earlier source release. Existing assets are retained, and only missing assets
are uploaded.

If publication fails after creating the tag or some assets, rerun the workflow
for the same commit to upload the remaining assets. A published immutable release
cannot accept additional assets. Older tags without the packaging configuration,
including `v1.0.1`, require a separate backfill procedure that builds from that
tag; rerunning the current workflow on a newer commit will not modify them.
