!
!     This common block contains pointers to file definition record
!     locations for wdm.  Values are initialized in subroutine WDBFIN.

COMMON/cdrloc/pfname, pmxrec, pfrrec, ptsnum, pdirpt
INTEGER :: pfname, pmxrec, pfrrec, ptsnum, pdirpt

SAVE/cdrloc/
