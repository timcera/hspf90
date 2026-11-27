SUBROUTINE zsits(Ifltab, Cpath, Itimes, Values, Nvals, Ibdate, Cunits, Ctype, Inflag, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdss_compression_state, ONLY: &
         JComp, &
         BAsev, &
         LBasev, &
         LDhigh
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Itimes
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Nvals
   INTEGER(KIND=INT32), INTENT(INOUT) :: Ibdate
   CHARACTER(*) :: Cunits
   CHARACTER(*) :: Ctype
   INTEGER, INTENT(INOUT) :: Inflag
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: iuhead, jqual
   EXTERNAL zsitsx
   !
   ! End of declarations
   !

   !     Store irregular interval time series data short version
   !     For user header or data compression flags, call ZSITSX

   !     INTEGER*6 IFLTAB(*), ITIMES(*), JQUAL, IUHEAD
   !     INTEGER IFLTAB(*), ITIMES(*)

   CALL zsitsx(Ifltab, Cpath, Itimes, Values, Nvals, Ibdate, jqual, .FALSE., Cunits, Ctype, &
         & iuhead, 0, Inflag, Istat)

   JComp = 0
   BAsev = 0.0
   LBasev = .FALSE.
   LDhigh = .FALSE.

END SUBROUTINE zsits
