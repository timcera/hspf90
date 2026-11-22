SUBROUTINE zpirts(Ifltab, Cpath, Npath, Ibuff, Kbuff, Idum, Ndum, Dates, Values, Nvals, Bdate, &
      & Cunits, Ctype, Inflag, Istat)
   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   INCLUDE 'ZDSSMZ.H'
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(INOUT) :: Ibuff
   INTEGER, INTENT(INOUT) :: Kbuff
   INTEGER, INTENT(INOUT) :: Idum
   INTEGER, INTENT(INOUT) :: Ndum
   REAL, INTENT(IN), DIMENSION(*) :: Dates
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Nvals
   REAL, INTENT(IN) :: Bdate
   CHARACTER(*) :: Cunits
   CHARACTER(*) :: Ctype
   INTEGER, INTENT(IN) :: Inflag
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ibdate, jdate
   INTEGER :: iflag
   EXTERNAL zmin2r, zr2min, zsits
   !
   ! End of declarations
   !
   !     SUBROUTINE ZPIRT6 (IFLTAB, CPATH, NPATH, IBUFF, KBUFF,
   !    * IDUM, NDUM, DATES, VALUES, NVALS, BDATE, CUNITS, CTYPE,
   !    * INFLAG, ISTAT)

   !     Replaced by ZSITS

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSMZ

   ibdate = Dates(1) + Bdate
   jdate = Dates(1)

   !     Convert fractions of a day to minutes
   CALL zr2min(Dates, Dates, jdate, Nvals)

   iflag = Inflag
   CALL zsits(Ifltab, Cpath(1:Npath), Dates, Values, Nvals, ibdate, Cunits, Ctype, iflag, Istat)

   !     Convert minutes back to fractions of a day
   CALL zmin2r(Dates, Dates, real(jdate), Nvals)

END SUBROUTINE zpirts
