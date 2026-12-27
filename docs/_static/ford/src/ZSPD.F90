SUBROUTINE zspd(Ifltab, Cpath, Nord, Ncurve, Ihoriz, C1unit, C1type, C2unit, C2type, Values, &
      Clabel, Label, Iuhead, Nuhead, Iplan, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdssbf_state, ONLY: igbuff, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(IN) :: Nord
   INTEGER, INTENT(IN) :: Ncurve
   INTEGER, INTENT(INOUT) :: Ihoriz
   CHARACTER(*), INTENT(IN) :: C1unit
   CHARACTER(*), INTENT(IN) :: C1type
   CHARACTER(*), INTENT(IN) :: C2unit
   CHARACTER(*), INTENT(IN) :: C2type
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   CHARACTER(*), INTENT(IN), DIMENSION(*) :: Clabel
   LOGICAL, INTENT(INOUT) :: Label
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Nuhead
   INTEGER, INTENT(INOUT) :: Iplan
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(12) :: ctemp
   INTEGER :: i, ichead, jtype, nihead, npath, nvals
   LOGICAL :: lfound
   EXTERNAL chrhol, chrlnb, zerror, zwritx
   !
   ! End of declarations
   !

   !     Store Paired DATA

   !     Written by Bill Charley

   !     INTEGER*6 IFLTAB(*), IUHEAD(*)

   !     INTEGER IFLTAB(*), IUHEAD(*)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSBF

   !     This common block is for HARRIS only!!!
   !ADD C.ZDSSTS

   CALL chrlnb(Cpath, npath)

   !     If a debug level is on, print out information
   IF (MLevel >= 7) THEN
      WRITE(MUnit, 99001) Nord, Ncurve, Ihoriz, Label, Iplan, Nuhead, Cpath(1:npath)
      99001 FORMAT(t5, "----- Enter ZSPD  -----", /, t11, "NORD:", i6, ",  NCURVE:", i4, ", " // &
            " IHORIZ:", &
            i4, /, t11, "LABEL: ", l1, ",  IPLAN:", i3, ",  NUHEAD:", i5, /, t11, &
            "Pathname: ", &
            a)
   END IF

   !     IF (IFLTAB(1).EQ.4) THEN
   !     CALL CHRLNB (CPATH, NPATH)
   !     IF (LABEL) THEN
   !     NLABEL = NCURVE
   !     ELSE
   !     NLABEL = 0
   !     ENDIF
   !     KLABEL = NLABEL
   !     KVALS = (NCURVE + 1) * NORD
   !     CALL ZPTPFD (IFLTAB, CPATH, NPATH, NORD, NCURVE, IHORIZ,
   !    * C1UNIT, C2UNIT, C1TYPE, C2TYPE, CLABEL, KLABEL, NLABEL, BUFF,
   !    * KLBUFF, NBUFF, VALUES, KVALS, NVALS, IPLAN, ISTAT)
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZSPD  ", 0, Ifltab, " ", 0, " ", 0)

   !     Error checking
   IF (Nord < 1) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99002) Nord, Cpath(1:npath)
      99002 FORMAT(/, " *** ERROR:  ZSPD;  The Number of Ordinates is Less", " than One ***", /, &
            " Number Supplied:", i6, /, " Pathname: ", a, /)
      Istat = -4
   ELSE IF (Ncurve < 1) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99003) Ncurve, Cpath(1:npath)
      99003 FORMAT(/, " *** ERROR:  ZSPD;  The Number of Curves is Less", " than One ***", /, &
            " Number Supplied:", i6, /, " Pathname: ", a, /)
      Istat = -5
   ELSE IF (Ncurve > 50) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99004) Ncurve, Cpath(1:npath)
      99004 FORMAT(/, " *** ERROR:  ZSPD;  The Number of Curves is Greater", " than 50 ***", /, &
            " Number Supplied:", i6, "  (Up to 50 curves may", " be stored in one record)", /, &
            " Pathname: ", a)
      Istat = -5
   ELSE

      IGbuff(1) = Nord
      IGbuff(2) = Ncurve
      IGbuff(3) = 1
      IF (Ihoriz == 2) IGbuff(3) = 2

      ctemp = C1unit
      CALL chrhol(ctemp, 1, 8, IGbuff(4), 1)
      ctemp = C1type
      CALL chrhol(ctemp, 1, 8, IGbuff(6), 1)
      ctemp = C2unit
      CALL chrhol(ctemp, 1, 8, IGbuff(8), 1)
      ctemp = C2type
      CALL chrhol(ctemp, 1, 8, IGbuff(10), 1)

      ctemp = " "
      DO i = 1, Ncurve
         IF (Label) ctemp = Clabel(i)
         CALL chrhol(ctemp, 1, 12, IGbuff((i * 3) + 9), 1)
      END DO

      nihead = (Ncurve * 3) + 11
      nvals = (Nord * (Ncurve + 1))
      jtype = 200

      CALL zwritx(Ifltab, Cpath, npath, IGbuff, nihead, ichead, 0, Iuhead, Nuhead, Values, nvals, &
            jtype, Iplan, Istat, lfound)
   END IF

   IF (MLevel >= 7) WRITE(MUnit, 99005) nvals, Istat
   99005 FORMAT(t5, "----- Exit ZSPD, Number of data values ", "stored:", i7, ",  Status:", i4, /)

   RETURN

END SUBROUTINE zspd
