!     SUBROUTINE ZRRTS6 ( IFLTAB, CPATH, CDATE, CTIME, NVALS, VALUES,

!    * CUNITS, CTYPE, IOFSET, ISTAT)

SUBROUTINE zrrts(Ifltab, Cpath, Cdate, Ctime, Nvals, Values, Cunits, Ctype, Iofset, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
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
   INTEGER(KIND=INT32), INTENT(INOUT) :: Iofset
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: icomp, kuhead, nuhead
   INTEGER(KIND=INT32) :: iqual, iuhead
   LOGICAL :: lqual
   EXTERNAL zrrtsx
   !
   ! End of declarations
   !

   !     Short version for retrieving regular interval time series data

   !     INTEGER*6 IFLTAB(*), IQUAL, IUHEAD

   !     INTEGER IFLTAB(*)

   lqual = .FALSE.
   nuhead = 0

   CALL zrrtsx(Ifltab, Cpath, Cdate, Ctime, Nvals, Values, iqual, .FALSE., lqual, Cunits, Ctype, &
         & iuhead, kuhead, nuhead, Iofset, icomp, Istat)

END SUBROUTINE zrrts
