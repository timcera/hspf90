SUBROUTINE zgirts(Ifltab, Cpath, Npath, Juls, Istime, Jule, Ietime, Ibuff, Kbuff, Idum, Ndum, &
      & Kvals, Dates, Values, Nvals, Bdate, Cunits, Ctype, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Kbuff
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER(KIND=INT32), INTENT(INOUT) :: Juls
   INTEGER, INTENT(INOUT) :: Istime
   INTEGER(KIND=INT32), INTENT(INOUT) :: Jule
   INTEGER, INTENT(INOUT) :: Ietime
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Kbuff) :: Ibuff
   INTEGER, INTENT(INOUT) :: Idum
   INTEGER, INTENT(INOUT) :: Ndum
   INTEGER, INTENT(INOUT) :: Kvals
   REAL, INTENT(INOUT), DIMENSION(*) :: Dates
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Nvals
   REAL, INTENT(OUT) :: Bdate
   CHARACTER(*) :: Cunits
   CHARACTER(*) :: Ctype
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ibdate, iuhead, jqual
   INTEGER :: inflag
   LOGICAL :: lqual
   EXTERNAL zmin2r, zritsx
   !
   ! End of declarations
   !

   !     SUBROUTINE ZGIRT6 (IFLTAB, CPATH, NPATH, JULS, ISTIME,
   !    * JULE, IETIME, IBUFF, KBUFF, IDUM, NDUM, KVALS, DATES, VALUES,
   !    * NVALS, BDATE, CUNITS, CTYPE, ISTAT)

   !     Get Irregular Time Series data
   !     Replaced by ZRITSX

   !     INTEGER*6 IFLTAB(*), IBUFF(KBUFF)

   !     INTEGER IFLTAB(*), IBUFF(KBUFF)
   !     INTEGER*6 JQUAL, IUHEAD

   inflag = 0
   IF (Istat == -11) inflag = 1
   IF (Istat == -12) inflag = 2
   IF (Istat == -13) inflag = 3
   Istat = 0

   CALL zritsx(Ifltab, Cpath(1:Npath), Juls, Istime, Jule, Ietime, Dates, Values, Kvals, Nvals, &
         & ibdate, jqual, .FALSE., lqual, Cunits, Ctype, iuhead, 0, Ndum, inflag, Istat)

   Bdate = ibdate
   CALL zmin2r(Dates, Dates, 0.0, Nvals)

END SUBROUTINE zgirts
