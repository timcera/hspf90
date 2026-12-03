SUBROUTINE zrpd(Ifltab, Cpath, Nord, Ncurve, Ihoriz, C1unit, C1type, C2unit, C2type, Values, &
      Kvals, Nvals, Clabel, Klabel, Label, Iuhead, Kuhead, Nuhead, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdssbf_state, ONLY: ngbuff, &
         igbuff, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(OUT) :: Nord
   INTEGER, INTENT(OUT) :: Ncurve
   INTEGER, INTENT(OUT) :: Ihoriz
   CHARACTER(*), INTENT(OUT) :: C1unit
   CHARACTER(*), INTENT(OUT) :: C1type
   CHARACTER(*), INTENT(OUT) :: C2unit
   CHARACTER(*), INTENT(OUT) :: C2type
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Kvals
   INTEGER, INTENT(OUT) :: Nvals
   CHARACTER(*), INTENT(OUT), DIMENSION(*) :: Clabel
   INTEGER, INTENT(INOUT) :: Klabel
   LOGICAL, INTENT(OUT) :: Label
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Kuhead
   INTEGER, INTENT(OUT) :: Nuhead
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(12) :: ctemp
   INTEGER :: i, ichead, jloc, n, nchead, nihead
   INTEGER(KIND=INT32) :: jtype
   LOGICAL :: lfound
   EXTERNAL holchr, zerror, zinqir, zreadx
   !
   ! End of declarations
   !

   !     Retrieve Paired Data

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IFLTAB(*), IUHEAD(*)

   !     INTEGER IFLTAB(*), IUHEAD(*)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSBF

   !     This common block is for HARRIS only!!!
   !ADD C.ZDSSTS

   !     If debug is on, print out information
   IF (MLevel >= 7) THEN
      WRITE(MUnit, 99001) Cpath, Kvals, Klabel, Kuhead
      99001 FORMAT(t5, "----- Enter ZRPD  -----", /, t11, "Pathname: ", a, /, t11, "KVALS:", i7, &
            ",  KLABEL:", i5, ",  KUHEAD:", i6)
   END IF
   Istat = 0

   !     IF (IFLTAB(1).EQ.4) THEN
   !     CALL CHRLNB (CPATH, NPATH)
   !     CALL ZGTPFD (IFLTAB, CPATH, NPATH, NORD, NCURVE, IHORIZ,
   !    * C1UNIT, C2UNIT, C1TYPE, C2TYPE, CLABEL, KLABEL, NLABEL, BUFF,
   !    * KLBUFF, NBUFF, VALUES, KVALS, NVALS, ISTAT)
   !     IF (NLABEL.GT.0) THEN
   !     LABEL = .TRUE.
   !     ELSE
   !     LABEL = .FALSE.
   !     ENDIF
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZRPD  ", 0, Ifltab, " ", 0, " ", 0)

   !     Get the info block, and read the first portion of the header
   CALL zreadx(Ifltab, Cpath, IGbuff, NGBUFF, nihead, ichead, 0, nchead, Iuhead, Kuhead, Nuhead, &
         Values, Kvals, Nvals, 0, lfound)

   IF (.NOT.lfound) THEN
      Istat = -1
      GOTO 200
   END IF

   CALL zinqir(Ifltab, "TYPE", ctemp, jtype)
   IF (jtype/=200) THEN
      IF (MLevel > 1) WRITE(MUnit, 99002) Cpath, jtype
      99002 FORMAT(" ----DSS---ZRPD;  ERROR:  Record specified was", &
            " not stored as Paired Data", &
            /, &
            " Record: ", a, /, " Type:", i5)
      Istat = 20
      GOTO 200
   END IF

   Nuhead = min0(Nuhead, Kuhead)
   nihead = min0(nihead, NGBUFF)
   Nord = IGbuff(1)
   Ncurve = IGbuff(2)
   Ihoriz = IGbuff(3)

   !     Check that there was enough space in the data array to retrieve
   !     all the data specified
   n = (Ncurve + 1) * Nord
   IF (n > Kvals) Istat = 1

   ctemp = " "
   CALL holchr(IGbuff(4), 1, 8, ctemp, 1)
   C1unit = ctemp
   CALL holchr(IGbuff(6), 1, 8, ctemp, 1)
   C1type = ctemp
   CALL holchr(IGbuff(8), 1, 8, ctemp, 1)
   C2unit = ctemp
   CALL holchr(IGbuff(10), 1, 8, ctemp, 1)
   C2type = ctemp

   ctemp = " "
   Label = .FALSE.
   Loop_1_1: DO i = 1, Ncurve
      jloc = (i * 3) + 9
      IF ((jloc + 2 > nihead) .OR. (i > Klabel)) THEN
         IF ((MLevel > 1) .AND. (i > 1)) WRITE(MUnit, 99003) Ncurve, Klabel
         99003 FORMAT(" -----DSS---ZRPD;  CAUTION:  More Lables Stored than", &
               " Buffer Size for Retrieving", /, " Number Stored:", i6, ",  Space Available:", &
               i6)
         EXIT Loop_1_1
      END IF
      CALL holchr(IGbuff(jloc), 1, 12, ctemp, 1)
      Clabel(i) = ctemp
      IF (ctemp(1:8)/="        ") Label = .TRUE.
   END DO Loop_1_1

   100 IF (MLevel >= 7) WRITE(MUnit, 99004) Nvals, lfound, Label, Istat
   99004 FORMAT(t10, "----- Exit ZRPD, Number of data values retrieved:", i7, /, t20, "Found:", l2,&
         ",  Labels:", l2, ",  Status:", i4)
   RETURN

   200 Nvals = 0
   Nuhead = 0
   GOTO 100

END SUBROUTINE zrpd
