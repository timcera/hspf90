SUBROUTINE zmovbk(Values, Iqual, Lqvals, Lqblok, Nstart, Nvals, Juls, Istime, Intl, Block, Iblock, &
      Ndata, Julsd, Istat, Iflag)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdsslz_state, ONLY: ltol, &
         tol
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN), DIMENSION(*) :: Values
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Iqual
   LOGICAL, INTENT(INOUT) :: Lqvals
   LOGICAL, INTENT(INOUT) :: Lqblok
   INTEGER, INTENT(INOUT) :: Nstart
   INTEGER, INTENT(IN) :: Nvals
   INTEGER(KIND=INT32), INTENT(IN) :: Juls
   INTEGER, INTENT(INOUT) :: Istime
   INTEGER(KIND=INT32), INTENT(INOUT) :: Intl
   REAL, INTENT(OUT), DIMENSION(*) :: Block
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Iblock
   INTEGER, INTENT(IN) :: Ndata
   INTEGER(KIND=INT32), INTENT(IN) :: Julsd
   INTEGER, INTENT(OUT) :: Istat
   INTEGER, INTENT(INOUT) :: Iflag
   !
   ! Local variable declarations
   !
   CHARACTER(9) :: cdate1, cdate2
   INTEGER :: i, ilim, j, m, n, npos, nstore
   LOGICAL, EXTERNAL :: leqner
   INTEGER, EXTERNAL :: nopers
   EXTERNAL juldat
   !
   ! End of declarations
   !

   !     INTERNAL SUBROUTINE FOR ZPTDTS AND ZGTDTS
   !     GIVEN A BUFFER OF INFO, WHICH STARTS AT PERIOD NSTART,
   !     AND ENDS AT NVALS, WITH THE TIME FOR PERIOD 1 OF JULS
   !     DAYS AND ISTIME MINUTES.

   !     PUT INFO IN ARRAY BLOCK AND UP TO MAX OF NDATA, WITH
   !     TIME FOR LOCATION 1 OF JULSD.  INTERVAL OF VALUES
   !     IS INTL IN MINUTES.

   !     VALUES is the array passed back to the users routine
   !     BLOCK is the array read or written to the DSS file

   !     IF IFLAG = 1, MOVE VALUES INTO BLOCK
   !     IF IFLAG = -1, UPDATE VALUES INTO BLOCK

   !     INTEGER*6 IQUAL(*), IBLOCK(*)

   !     INTEGER IQUAL(*), IBLOCK(*)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSLZ

   Istat = 0
   IF (MLevel >= 9) THEN
      CALL juldat(Juls, 114, cdate1, n)
      CALL juldat(Julsd, 114, cdate2, n)
      WRITE(MUnit, 99001) Nstart, Nvals, Juls, Istime, Ndata, Julsd, cdate1, cdate2, Lqvals, &
            Lqblok
      99001 FORMAT(t10, "----- ENTERING ZMOVBK ", /, t5, "NSTART:", i5, t20, "NVALS:", i5, /, t5, &
            "JULS:", i5, t20, "ISTIME:", i5, /, t5, "NDATA:", i5, t20, "JULSD:", i5, /, t5, &
            "JULS:", a, t25, "JULSD:", a, /, t5, "Value Quality Flag: ", l1, &
            ",  Block Qualtiy Flag: ", l1)
   END IF

   !     GET THE NUMBER OF PERIODS FROM START OF BLOCK TO VALUES
   npos = nopers(Intl, 0, Julsd, 0, Juls, Istime) + Nstart - 1
   IF (npos < 1) THEN

      !     ------ERROR CONDITIONS-------

      CALL juldat(Juls, 114, cdate1, n)
      CALL juldat(Julsd, 114, cdate2, n)
      WRITE(MUnit, 99002) Juls, Istime, npos, Julsd, cdate1, cdate2
      99002 FORMAT(//, " ***** ERROR - ZMOVBK - Illegal Starting Date", 4(2X, i6)/, &
            " Start Date: " &
            , a, &
            "  Block Date: ", a/)
      Istat = 21
      RETURN
   END IF

   !     Find Upper Limit

   nstore = Ndata - npos + 1
   j = Nvals - Nstart + 1
   IF (j < nstore) nstore = j
   ilim = Nstart + nstore - 1

   IF (MLevel >= 9) WRITE(MUnit, 99003) npos, Ndata, nstore, ilim
   99003 FORMAT(t10, " --- ZMOVBK CALCULATIONS --", /, t5, "NPOS:", i5, t20, "NDATA:", i5, /, t5, &
         "NSTORE:", i5, t20, "ILIM:", i5)

   !     Now move block
   !     Prepare block to be stored (called by ZSRTS)

   !     Is data quality used?
   IF ((.NOT.Lqvals) .AND. (.NOT.Lqblok)) THEN
      m = npos - 1

      DO i = Nstart, ilim
         m = m + 1
         IF (Iflag < 0) THEN
            IF (Iflag == -1) THEN
               IF ((Block(m) > -900.0) .OR. (Block(m) < -910.0)) CYCLE
            ELSE IF (Iflag == -4) THEN
               IF ((Values(i) < -900.0) .AND. (Values(i) > -910.0)) CYCLE
            END IF
         END IF
         IF (LTol) THEN
            IF (.NOT.(leqner(Block(m), Values(i), TOl))) Block(m) = Values(i)
         ELSE
            Block(m) = Values(i)
         END IF
      END DO

   ELSE

      !     Data quality used
      m = ((npos - 1) * 2) - 1
      DO i = Nstart, ilim
         m = m + 2
         IF (Iflag < 0) THEN
            IF (Iflag == -1) THEN
               IF ((Block(m) > -900.0) .OR. (Block(m) < -910.0)) CYCLE
            ELSE IF (Iflag == -4) THEN
               IF ((Values(i) < -900.0) .AND. (Values(i) > -910.0)) CYCLE
            END IF
         END IF
         IF (LTol) THEN
            IF (.NOT.(leqner(Block(m), Values(i), TOl))) Block(m) = Values(i)
         ELSE
            Block(m) = Values(i)
         END IF
         IF (Lqvals) Iblock(m + 1) = Iqual(i)
      END DO

   END IF

   !     Update pointers
   Nstart = ilim + 1
   RETURN

END SUBROUTINE zmovbk
