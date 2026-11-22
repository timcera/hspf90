!     include file CSPUVR.INC - common block to store special action
!     user defined variable names
COMMON/cspuvr/spucnt, spupos, sputyp, spusub, spuadd, spuact, spufrc

INTEGER :: spucnt, spupos(mxspuv), sputyp(mxspuv), &
           spusub(3, mxspux), spuadd(mxspux), spuact(mxspux)
REAL :: spufrc(mxspux)

COMMON/spuvnc/spuvnm, spunam
CHARACTER(LEN=6) :: spuvnm(mxspuv), spunam(mxspux)

EQUIVALENCE(spuvnm, spuvn1), (spunam, spuna1)
CHARACTER(LEN=1) :: spuvn1(mxspuv*6), spuna1(mxspux*6)

!     SPUCNT - number of UVNAMEs
!     SPUPOS - position in buffer of first member variable in UVNAME
!     SPUTYP - OMCODE of all member variables in UVNAME
!     SPUSUB - subscripts of member variable in buffer
!     SPUADD - address of member variable in buffer
!     SPUACT - action code of member variable: 1-MOVT; 2-MOV1; 3-MOV2
!     SPUFRC - fraction of member variable in buffer

!     SPUVNM - name of UVNAME
!     SPUNAM - name of member variable
