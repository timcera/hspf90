SUBROUTINE zrits(Ifltab, Cpath, Juls, Istime, Jule, Ietime, Itimes, Values, Kvals, Nvals, Ibdate, &
      & Cunits, Ctype, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER(KIND=INT32), INTENT(INOUT) :: Juls
   INTEGER, INTENT(INOUT) :: Istime
   INTEGER(KIND=INT32), INTENT(INOUT) :: Jule
   INTEGER, INTENT(INOUT) :: Ietime
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Itimes
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Kvals
   INTEGER, INTENT(INOUT) :: Nvals
   INTEGER(KIND=INT32), INTENT(INOUT) :: Ibdate
   CHARACTER(*) :: Cunits
   CHARACTER(*) :: Ctype
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: iuhead, jqual
   LOGICAL :: lqual
   INTEGER :: ndum
   EXTERNAL zritsx
   !
   ! End of declarations
   !

   !     Retrieve irregular time series data
   !     Short version
   !     For data quailty or user header call ZRITSX

   !     INTEGER*6 IFLTAB(*), ITIMES(*), IUHEAD, JQUAL
   !     INTEGER IFLTAB(*), ITIMES(*)

   CALL zritsx(Ifltab, Cpath, Juls, Istime, Jule, Ietime, Itimes, Values, Kvals, Nvals, Ibdate, &
         & jqual, .FALSE., lqual, Cunits, Ctype, iuhead, 0, ndum, 0, Istat)

END SUBROUTINE zrits
