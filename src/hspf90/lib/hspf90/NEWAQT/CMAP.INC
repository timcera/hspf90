!
!     include file CMAP.INC
!     common block for storage of map data structure
INCLUDE 'PMXMAP.INC'

COMMON/cmap/mapdev, mapbrd, intact, mpnmfg, mpnmcl, &
   sfcolr, ufcolr, sbcolr, ubcolr, backcl, mpnmsz, rlat, rlng, lsize, legflg, basey, &
   basex, lgsize, legcol, nmaps, curmap
INTEGER :: mapdev, mapbrd, intact, mpnmfg(mxmap), mpnmcl(mxmap), &
           sfcolr, ufcolr, sbcolr, ubcolr, backcl(2), &
           legflg(mxmap), legcol(mxmap), nmaps, curmap
REAL :: mpnmsz(mxmap), lsize, rlat(2, mxmap), rlng(2, mxmap), &
        basey(mxmap), basex(mxmap), lgsize(mxmap)

SAVE/cmap/

COMMON/cmapc/basnam, cmsid
CHARACTER(LEN=64) :: basnam(mxmap)
CHARACTER(LEN=8) :: cmsid(mxmap)
