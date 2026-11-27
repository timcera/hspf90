!
!     include file CCLAS.INC
!     common block for storage of class data structure

INCLUDE 'PMXCLS.INC'
INCLUDE 'PMXTS.INC'

COMMON/cclas/nclas, cact, csym, ccun, ccsl, cdsnct, cdsn, cadsnc, clocct, cmsize
INTEGER :: nclas, cact(mxclas), csym(mxclas), &
           ccun(mxclas), ccsl(mxclas), cdsnct(mxclas), &
           cdsn(mxts, mxclas), cadsnc(mxclas), clocct(mxclas)
REAL :: cmsize(mxclas)

COMMON/cclasc/csen, cloc, ccon
CHARACTER(LEN=8) :: csen(mxclas), cloc(mxclas), ccon(mxclas)
