!     SUBROUTINE ZSRTS6 ( IFLTAB, CPATH, CDATE, CTIME, NVALS, VALUES,

!    * CUNITS, CTYPE, IPLAN, ISTAT)

SUBROUTINE zsrts(Ifltab, Cpath, Cdate, Ctime, Nvals, Values, Cunits, Ctype, Iplan, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdss_compression_state, ONLY: JComp, &
         BAsev, &
         LBasev, &
         LDhigh, &
         NPrec
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   CHARACTER(*) :: Cdate
   CHARACTER(*) :: Ctime
   INTEGER, INTENT(INOUT) :: Nvals
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   CHARACTER(*) :: Cunits
   CHARACTER(*) :: Ctype
   INTEGER, INTENT(INOUT) :: Iplan
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ihead, iqual
   INTEGER :: nhead
   EXTERNAL zsrtsx
   !
   ! End of declarations
   !

   !     Store regular interval time series data short version
   !     For data compression, quality flags or user header informaiton
   !     use the extended version (ZSRTSX)

   !     INTEGER*6 IFLTAB(*), IQUAL, IHEAD

   !     INTEGER IFLTAB(*)

   nhead = -1

   CALL zsrtsx(Ifltab, Cpath, Cdate, Ctime, Nvals, Values, iqual, .FALSE., Cunits, Ctype, ihead, &
         & nhead, Iplan, JComp, BAsev, LBasev, LDhigh, NPrec, Istat)

   JComp = 0
   BAsev = 0.0
   LBasev = .FALSE.
   LDhigh = .FALSE.

END SUBROUTINE zsrts
