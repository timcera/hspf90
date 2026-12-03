SUBROUTINE zritsx(Ifltab, Cpath, Juls, Istime, Jule, Ietime, Itimes, Values, Kvals, Nvals, Ibdate, &
      Iqual, Lqual, Lqread, Cunits, Ctype, Iuhead, Kuhead, Nuhead, Inflag, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdssts_state, ONLY: klbuff, &
         ilbuff, &
         buff, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: KIHEAD = 20
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER(KIND=INT32), INTENT(IN) :: Juls
   INTEGER, INTENT(IN) :: Istime
   INTEGER(KIND=INT32), INTENT(IN) :: Jule
   INTEGER, INTENT(IN) :: Ietime
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Itimes
   REAL, INTENT(OUT), DIMENSION(*) :: Values
   INTEGER, INTENT(INOUT) :: Kvals
   INTEGER, INTENT(OUT) :: Nvals
   INTEGER(KIND=INT32), INTENT(OUT) :: Ibdate
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Iqual
   LOGICAL, INTENT(INOUT) :: Lqual
   LOGICAL, INTENT(OUT) :: Lqread
   CHARACTER(*), INTENT(OUT) :: Cunits
   CHARACTER(*), INTENT(OUT) :: Ctype
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Kuhead
   INTEGER, INTENT(INOUT) :: Nuhead
   INTEGER, INTENT(INOUT) :: Inflag
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(9) :: cdate, cdate1, cdate2
   CHARACTER(80) :: cpath1
   CHARACTER(20) :: cscrat
   CHARACTER(4) :: ctemp
   INTEGER :: i, iary, iblock, iday, idum, iet, iforwd, imon, imult, incblk, ist, iyr, j, k, kb, &
         minblk, n, nb, ndate1, ndate2, nihead, npath
   INTEGER(KIND=INT32) :: i6, idtype, iunit, jdate, jle, jls, jqual, jtime, jul
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER, EXTERNAL :: ictime, jliymd
   INTEGER(KIND=INT32), DIMENSION(KIHEAD) :: iihead
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   LOGICAL :: lcase, lf, lfound, lgetq, lnext, lprev
   EXTERNAL chrlnb, datcll, holchr, juldat, zerror, zinqir, zirbeg, zreadx, zupath
   !
   ! End of declarations
   !

   !     Main subroutine for retrieving irregular time series data

   !     Written by Bill Charley

   !     09JUL87 - Alaric Clinton  add the next and
   !    previous (see ISTAT) capability

   !     variables
   !       LPREV - get the previous data value
   !       LCASE - special case of the previous value being the last
   !                value of the previous block
   !       LNEXT - get the next data value
   !       IFORWD - (1) increment time (-1) decrement time

   !     special cases
   !       1) previous value not in the current record
   !       2) next value not in the current record
   !       3) time window contains an initial empty intervals
   !       4) time window contains internal empty intervals
   !       5) entire time window is empty

   !     notes
   !       1) should the time window be empty, NVALS is returned as zero;
   !          otherwise one or two extra data values may be inclued
   !          depending on ISTAT

   !     INTEGER*6 IFLTAB(*), IQUAL(*), ITIMES(*), IUHEAD(*), JTIME, I6
   !     INTEGER IFLTAB(*), IQUAL(*), ITIMES(*), IUHEAD(*)

   !     INTEGER*6 IIHEAD(KIHEAD)
   !     INTEGER IIHEAD(KIHEAD)

   !ADD C.ZDSSMZ

   !ADD C.ZDSSTS

   IF (MLevel >= 9) THEN
      cdate1 = " "
      cdate2 = " "
      IF (Istime >= 0) THEN
         CALL juldat(Juls, 114, cdate1, ndate1)
         CALL juldat(Jule, 114, cdate2, ndate2)
      END IF
      WRITE(MUnit, 99001) Juls, Istime, cdate1, Jule, Ietime, cdate2
      99001 FORMAT(t10, "----- ENTERING ZRITSX-----", /, t5, "Starting date and time:", 3X, 2I8, 2X&
            , a, &
            /, t5, "Ending date and time:  ", 3X, 2I8, 2X, a)
      WRITE(MUnit, 99002) Cpath
      99002 FORMAT(t5, "Pathname: ", a)
      WRITE(MUnit, 99003) Kvals, Inflag
      99003 FORMAT(t5, "Data dimension limit:", i6, "  INFLAG:", i3)
   END IF

   !     IF (IFLTAB(1).EQ.4) THEN
   !     CALL CHRLNB (CPATH, NPATH)
   !     N = NIBUFF
   !     CALL ZGIRTS (IFLTAB, CPATH, NPATH, JULS, ISTIME, JULE, IETIME,
   !    * BUFF, KLBUFF, INTBUF, N, KVALS, ITIMES, VALUES,
   !    * NVALS, BDATE, CUNITS, CTYPE, ISTAT)
   !     IBDATE = BDATE
   !     CALL ZR2MIN (ITIMES, ITIMES, 0, NVALS)
   !     LQREAD = .FALSE.
   !     NUHEAD = 0
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZRITSX", 0, Ifltab, " ", 0, " ", 0)

   CALL zinqir(Ifltab, "UNIT", ctemp, iunit)
   lfound = .FALSE.
   Lqread = .FALSE.

   !     Check for reading just one record (no time window)

   IF (Istime == -2) THEN

      Istat = 0
      kb = KLBUFF
      CALL zreadx(Ifltab, Cpath, iihead, KIHEAD, nihead, idum, 0, n, Iuhead, Kuhead, Nuhead, BUff, &
            kb, nb, 2, lf)

      lfound = lf

      IF (lf) THEN

         !     Check to be sure that the data is irregular-interval time series
         CALL zinqir(Ifltab, "TYPE", cscrat, idtype)
         IF (idtype/=110) THEN

            IF (MLevel >= 1) WRITE(MUnit, 99004) Cpath, idtype
            99004 FORMAT(/, " *****DSS*** ZRITS:  FATAL ERROR  - The Data is not", &
                  " Irregular-Interval Time Series", /, " Pathname: ", a, /, " Data Type:", i5, &
                  /)
            Istat = 20
            GOTO 300
         ELSE

            lgetq = .FALSE.
            CALL zinqir(Ifltab, "QUAL", cscrat, jqual)
            IF (jqual == 1) THEN
               imult = 3
               IF (Lqual) lgetq = .TRUE.
            ELSE
               imult = 2
               cpath1 = Cpath
            END IF

            !     Check to be sure we retrieved a full block
            j = iihead(2) * 2
            !     Not enough room to move all the data into the array
            IF (KLBUFF < j) GOTO 400

            !     Move data from buff into values and dates
            Nvals = iihead(2)
            DO i = 1, Nvals
               j = ((i - 1) * imult) + 1
               Itimes(i) = ilbuff(j)
               Values(i) = BUff(j + 1)
               IF (lgetq) Iqual(i) = ilbuff(j + 2)
            END DO

            Ibdate = iihead(3)
         END IF

      END IF

   ELSE

      !     A time window was specified - read blocks

      !     set next and previous variables
      iforwd = 1
      lcase = .FALSE.
      lprev = .FALSE.
      lnext = .FALSE.
      IF ((Inflag == 1) .OR. (Inflag == 3)) lprev = .TRUE.
      IF ((Inflag == 2) .OR. (Inflag == 3)) lnext = .TRUE.

      Ibdate = Juls
      Nvals = 0
      Istat = 0

      CALL zupath(Cpath, ibpart, iepart, ilpart, Istat)
      IF (Istat == 0) CALL zirbeg(Ifltab, Juls, Cpath(ibpart(5):iepart(5)), iyr, imon, iday, &
            iblock, minblk, incblk)

      IF ((iblock <= 0) .OR. (Istat/=0)) THEN

         IF (MLevel >= 1) WRITE(MUnit, 99005) cpath1(1:npath)
         99005 FORMAT(" -----DSS*** ZRITS;  ERROR:  Unable to Recognize", &
               " Pathname as Irregular Time-Series", /, " Pathname: ", a)
         Istat = 24
         GOTO 300
      ELSE

         !     Get the date of the first block
         jul = iymdjl(iyr, imon, iday)
         cpath1 = Cpath(1:ibpart(4) - 1) // "01JAN1900/" // Cpath(ibpart(5):iepart(6) + 1)
         CALL chrlnb(cpath1, npath)
         GOTO 100
      END IF

      !     Get dates of subsequent blocks

      50 IF (iblock == 1) THEN
         !     Increment by day
         jul = iymdjl(iyr, imon, iday) + iforwd
         k = jliymd(jul, iyr, imon, iday)

      ELSE IF (iblock == 2) THEN
         !     Increment by month
         imon = imon + iforwd
         IF ((imon < 1) .OR. (imon > 12)) THEN
            iyr = iyr + iforwd
            imon = imon - 12 * iforwd
         END IF
         jul = iymdjl(iyr, imon, iday)

      ELSE IF (iblock == 3) THEN
         !     Increment by year
         iyr = iyr + iforwd
         jul = iymdjl(iyr, imon, iday)

      ELSE IF (iblock == 4) THEN
         !     Increment by decade
         iyr = iyr + 10 * iforwd
         jul = iymdjl(iyr, imon, iday)

      ELSE IF (iblock == 5) THEN
         !     Increment by decade
         iyr = iyr + 100 * iforwd
         jul = iymdjl(iyr, imon, iday)
      END IF

      !     set IFORWD to increment

      100 iforwd = 1

      IF (MLevel >= 9) WRITE(MUnit, 99006) Jule, jul
      99006 FORMAT(t5, "At 200, JULE, JUL: ", 2I8)
      IF ((MLevel >= 9) .AND. (Inflag/=0)) WRITE(MUnit, 99007) lprev, lnext, lcase
      99007 FORMAT(t5, "LPREV:", l2, "  LNEXT:", l2, "  LCASE:", l2)

      !     have we reached the end of the time window - may get the next
      !     value if provided the time window isn't empty
      IF (.NOT.((Jule < jul) .AND. (.NOT.lnext))) THEN

         !     FORM THE PATHNAME
         CALL juldat(jul, 104, cdate, ndate1)
         cpath1(ibpart(4):ibpart(4) + 8) = cdate

         kb = KLBUFF
         !!!!!!!!!!!
         CALL zreadx(Ifltab, cpath1, iihead, KIHEAD, nihead, idum, 0, n, Iuhead, Kuhead, Nuhead, &
               BUff, kb, nb, 2, lf)

         !     record not found
         IF (.NOT.lf) THEN

            !     is the first record found is empty - go to the next one
            IF (lprev) THEN
               lcase = .TRUE.
               lprev = .FALSE.
               iforwd = -1
               GOTO 50
            END IF

            !     previous value not found - first data point is missing
            IF (lcase) THEN
               lcase = .FALSE.
               !     go to the next (initial) record
               GOTO 50

               !     next value not found - test for overflow
            ELSE IF (lnext) THEN

               !     if the time series has initial empty intervals do not end
               IF (jul > Jule) GOTO 200
               !     if the series is missing an interval in the middle
               GOTO 50

               !     missing record is within the time window
            ELSE
               GOTO 50
            END IF
         END IF

         !     A valid record was read
         lfound = .TRUE.
         lgetq = .FALSE.
         CALL zinqir(Ifltab, "QUAL", cscrat, jqual)
         IF (jqual == 1) THEN
            imult = 3
            IF (Lqual) lgetq = .TRUE.
         ELSE
            imult = 2
         END IF

         !     Check to be sure we retrieved a full block
         j = iihead(2) * 2
         !     Not enough room to move all the data into the array
         IF (KLBUFF < j) GOTO 400

         !     MOVE BUFF INTO DATES AND VALUES ARRAY

         jdate = iihead(3)
         jtime = ilbuff(1)

         !     previous value not in the block
         IF (lprev) THEN
            jtime = Istime
            IF (MLevel >= 9) THEN
               n = ictime(jdate, ilbuff(1), Ibdate, jtime)
               WRITE(MUnit, 99008) jdate, ilbuff(1), Ibdate, jtime, n
               99008 FORMAT(t5, "LPREV TRUE, JDATE, ILBUFF(1), IBDATE, JTIME, ICTIME:", /, t15, 5I8)
            END IF
            IF (ictime(jdate, ilbuff(1), Ibdate, jtime) >= 0) THEN
               lcase = .TRUE.
               lprev = .FALSE.
               iforwd = -1
               GOTO 50
            END IF
         END IF

         !     get the last value from the record - special case
         IF (lcase) THEN
            lcase = .FALSE.
            Ibdate = iihead(3)
            n = ((iihead(2) - 1) * imult) + 1
            Itimes(1) = ilbuff(n)
            Values(1) = BUff(n + 1)
            IF (lgetq) Iqual(1) = ilbuff(n + 2)
            Nvals = 1
            GOTO 50
         END IF

         !     LOOK FOR FIRST VALUE IN OUR TIME WINDOW
         DO i = 1, iihead(2)
            iary = i
            j = ((i - 1) * imult) + 1
            jtime = Istime
            IF (ictime(jdate, ilbuff(j), Juls, jtime) >= 0) GOTO 120
         END DO

         !     Found no requested data in this record
         GOTO 50

         !     get the previous value, and turn off LPREV
         120 IF (lprev) THEN
            lprev = .FALSE.
            iary = iary - 1
         END IF

         !     NOW MOVE DATA FROM BUFF INTO VALUES AND DATES
         DO i = iary, iihead(2)
            !     if LNEXT is set read one more value
            j = ((i - 1) * imult) + 1
            jtime = Ietime
            IF ((ictime(jdate, ilbuff(j), Jule, jtime) > 0) .AND. (.NOT.lnext)) GOTO 200
            Nvals = Nvals + 1
            IF (Nvals > Kvals) GOTO 500
            i6 = jdate - Ibdate
            Itimes(Nvals) = (i6 * 1440) + ilbuff(j)
            Values(Nvals) = BUff(j + 1)
            IF (lgetq) Iqual(Nvals) = ilbuff(j + 2)
            !     only executed if LNEXT was true above
            jtime = Ietime
            IF (ictime(jdate, ilbuff(j), Jule, jtime) > 0) GOTO 200
         END DO

         !     Go back and read next record

         GOTO 50
      END IF

   END IF

   !     Completed
   200 IF ((Nvals == 0) .AND. (Istat == 0)) Istat = 4
   IF (Lqual) THEN
      Lqread = .FALSE.
      IF (lgetq) Lqread = .TRUE.
   END IF

   IF (.NOT.lfound) THEN
      IF (MLevel >= 2) WRITE(MUnit, 99009) iunit, cpath1
      99009 FORMAT(" -----DSS*** ZRITS:  Caution - Missing Block of Data;", " Unit:", i4, /, &
            " Pathname: ", a)
      Nvals = 0
      Ibdate = 0
      Istat = 4

   ELSE

      !     MOVE HEADER INFORMATION INTO ARGUMENTS
      CALL holchr(iihead(6), 1, 8, cscrat, 1)
      Cunits = cscrat
      CALL holchr(iihead(8), 1, 8, cscrat, 1)
      Ctype = cscrat

   END IF

   300 IF (MLevel >= 9) THEN
      WRITE(MUnit, 99010) Nvals, Istat
      99010 FORMAT(t5, "----- Exiting ZRITS;  Number of Data:", i7, ",  Status:", i4)

      IF ((Nvals < Kvals) .AND. (Nvals > 0)) THEN

         CALL datcll(Ibdate, Itimes(1), jls, ist)
         CALL juldat(jls, 104, cdate1, ndate1)
         CALL datcll(Ibdate, Itimes(Nvals), jle, iet)
         CALL juldat(jle, 104, cdate2, ndate2)

         WRITE(MUnit, 99011) jls, ist, cdate1, jle, iet, cdate2, Ibdate
         99011 FORMAT(t10, "Date of first value: ", 2I8, 2X, a, /, t10, "Date of Last value:  ", &
               2I8, &
               2X, a, /, t10, "Base date: ", i8, /)

      END IF
   END IF

   RETURN

   !     ERROR STATEMENTS
   400 IF (MLevel >= 1) WRITE(MUnit, 99012) KLBUFF, j, cpath1(1:npath)
   99012 FORMAT(/" ***** Error:  ZRITS:  Buffer size not large enough", /, &
         " to read the record specified", /, " Buffer size:", i6, "  Record size:", i6, /, &
         " Pathname: ", a, /)
   Istat = 21
   GOTO 300

   500 IF (MLevel >= 5) WRITE(MUnit, 99013) Nvals, Kvals, cpath1(1:npath)
   99013 FORMAT(" ***** WARNING - ZRITS;  Number of Data Found", &
         " Exceeds Dimension Limit - Reading Terminated *****", /, " Number Found: ", i6, &
         "   Dimension Limit: ", i6, /, " Pathname: ", a)
   Istat = 1
   GOTO 300

END SUBROUTINE zritsx
