SUBROUTINE zscomp(Icomp, Base, Lbase, Lhigh, Npre)
   USE hec_zdss_compression_state, ONLY: JComp, &
         BAsev, &
         LBasev, &
         LDhigh, &
         NPrec
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Icomp
   REAL, INTENT(IN) :: Base
   LOGICAL, INTENT(IN) :: Lbase
   LOGICAL, INTENT(IN) :: Lhigh
   INTEGER, INTENT(IN) :: Npre
   !
   ! End of declarations
   !

   !     This routine sets compression values for storing time-
   !     series data for routines ZSRTS and ZSITS.  If compression
   !     is to be used (and not the default compression), this
   !     routine must be called each time before one of these
   !     routines (i.e., compression settings are not remembered).

   !     Written by Bill Charley at HEC, 1989

   !ADD C.ZDSSMZ

   IF (MLevel >= 9) WRITE(MUnit, 99001) Icomp, Base, Lbase, Lhigh, Npre
   99001 FORMAT(t11, "-----DSS---DEBUG:  Enter ZSCOMP", /, t11, "COMP:", i5, ",  BASEV:", f8.2, &
         &",  LBASEV:", l2, /t11, "LDHIGH:", l2, ",  NPREC:", i4)

   JComp = Icomp
   BAsev = Base
   LBasev = Lbase
   LDhigh = Lhigh
   NPrec = Npre

END SUBROUTINE zscomp
