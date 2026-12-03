SUBROUTINE zsitsx(Ifltab, Cpath, Itimes, Values, Nvalue, Ibdate, Jqual, Lsqual, Cunits, Ctype, &
      Iuhead, Nuhead, Inflag, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdssnz_state, ONLY: nldata
   USE hec_zdssts_state, ONLY: klbuff, &
         nibuff, &
         ilbuff, &
         intbuf, &
         buff, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER(KIND=INT32), DIMENSION(*) :: Itimes
   REAL, INTENT(IN), DIMENSION(*) :: Values
   INTEGER, INTENT(IN) :: Nvalue
   INTEGER(KIND=INT32) :: Ibdate
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Jqual
   LOGICAL, INTENT(IN) :: Lsqual
   CHARACTER(*), INTENT(IN) :: Cunits
   CHARACTER(*), INTENT(IN) :: Ctype
   INTEGER(KIND=INT32), DIMENSION(*) :: Iuhead
   INTEGER :: Nuhead
   INTEGER, INTENT(IN) :: Inflag
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(9) :: cdate, cdate1, cdate2
   CHARACTER(80) :: cpath1
   CHARACTER(20) :: cscrat
   CHARACTER(4) :: ctime1, ctime2
   INTEGER :: i, ibeg, iblock, ibsize, ichead, iday, iend, ietime, imon, imult, incblk, ipos, ist, &
         istime, itime, itype, iyr, j, jbsize, jpos, k, minblk, n, nd, nda, ndown, nihead, &
         npairs, npath, nvals
   INTEGER(KIND=INT32) :: i1440, i6, idate, jtime, jul, jule, juleb, juls, julsb, nqual
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER, EXTERNAL :: ictime, m2ihm
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   LOGICAL :: lclear, lf, lqual
   EXTERNAL chrhol, chrlnb, datcll, juldat, zerror, zincbk, zinqir, zirbeg, zirdow, zreadx, zset, &
         zupath, zwritx
   !
   ! End of declarations
   !
   !
   !     Z - Store - IRregular - Time - Series  data into DSS database
   !     (Extended version)
   !
   !     Written by Bill Charley
   !
   !
   !     --- Arguments ---
   !     Input:
   !         IFLTAB -  File table array used in ZOPEN CALL (DIM to 1200)
   !         CPATH  - Pathname
   !         VALUES - The data values to be stored by the subroutine.
   !         ITIMES - An array containing the minutes of each data value,
   !                  from the base date, IBDATE
   !         NVALS -  Number if date/value pairs to store.
   !         IBDATE -  Base date - real julian date of starting time; add
   !                  ITIMES(I) to this to get the date for (I).
   !         CUNITS - Units of data, CHARACTER*8
   !         CTYPE -  Type of data, CHARACTER*8
   !         INFLAG - Flag to indicate whether to replace or merge new data
   !                  with old data. Replace for editing/changing data,
   !                  merge for adding data.
   !                  = 0  FOR MERGE
   !                  = 1  FOR REPLACE
   !
   !         ISTAT -  Status parameter on operation
   !                  = 0 IF OK
   !                  = 4 IF NO DATA FOUND
   !                  .GE. 10 IF A 'FATAL' ERROR OCCURED
   !
   !
   !     INTEGER*6 IFLTAB(*), JQUAL(*), ITIMES(*), IUHEAD(*)               H
   !     INTEGER IFLTAB(*), JQUAL(*), ITIMES(*), IUHEAD(*)                 u
   !
   !     INTEGER*6 JTIME, I6, I1440                                        H
   !
   !
   !
   !ADD C.ZDSSMZ
   !
   !ADD C.ZDSSNZ
   !
   !ADD C.ZDSSTS
   !
   !
   Istat = 0
   ipos = 1
   i1440 = 1440
   nvals = Nvalue
   !
   !     Get beginning and ending dates from DATE array
   CALL datcll(Ibdate, Itimes(1), juls, istime)
   CALL datcll(Ibdate, Itimes(nvals), jule, ietime)
   !
   IF (MLevel >= 9) THEN
      CALL juldat(juls, 114, cdate1, n)
      CALL juldat(jule, 114, cdate2, n)
      WRITE(MUnit, 99001) juls, istime, cdate1, jule, ietime, cdate2, Cpath
      99001 FORMAT(T10, "----- ENTERING ZSITS-----", /, T5, "Starting date and time: ", 3X, 2I8, 2X&
            , A, &
            /, T5, "Ending date and time:   ", 3X, 2I8, 2X, A, /, T5, "Pathname: ", A)
      WRITE(MUnit, 99002) KLBUFF, nvals, Inflag
      99002 FORMAT(T5, "BUFF DIM:", I5, "  NUMBER OF DATA:", I6, ",  INFLAG:", I4)
      j = nvals
      IF (j > 25) j = 25
      DO i = 1, j
         WRITE(MUnit, 99003) i, Itimes(i), Values(i)
         99003 FORMAT(" Element", I4, ",  Time:", I8, ",  Value:", F10.1)
      END DO
   END IF
   !
   !     IF (IFLTAB(1).EQ.4) THEN
   !     CALL CHRLNB (CPATH, NPATH)
   !     N = NIBUFF
   !     BDATE = IBDATE
   !     CALL ZMIN2R (ITIMES, ITIMES, 0.0, NVALS)
   !     CALL ZPIRTS (IFLTAB, CPATH, NPATH, BUFF, KLBUFF, INTBUF,
   !    * N, ITIMES, VALUES, NVALS, BDATE, CUNITS, CTYPE,
   !    * INFLAG, ISTAT)
   !     CALL ZR2MIN (ITIMES, ITIMES, 0, NVALS)
   !     RETURN
   !     ENDIF
   !
   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZSITSX", 0, Ifltab, " ", 0, " ", 0)
   !
   !     Check that the dates are in order
   IF (nvals/=1) THEN
      DO j = 1, nvals - 1
         k = j + 1
         IF (Itimes(k) <= Itimes(j)) THEN
            WRITE(MUnit, 99004) Cpath, Itimes(j), Itimes(k)
            99004 FORMAT(" -----DSS*** ZSITS:  Error - Times are not Ascending:", /, &
                  " Pathname: ", &
                  A, &
                  /, " Relative Times: ", 2I10)
            !
            !     Figure out dates/times to write out in a nice fashion
            CALL datcll(Ibdate, Itimes(j), idate, itime)
            CALL juldat(idate, 104, cdate1, nd)
            nd = m2ihm(itime, ctime1)
            !
            CALL datcll(Ibdate, Itimes(k), idate, itime)
            CALL juldat(idate, 104, cdate2, nd)
            nd = m2ihm(itime, ctime2)
            WRITE(MUnit, 99005) j, Values(j), Itimes(j), cdate1, ctime1, k, Values(k), Itimes(k), &
                  cdate2, ctime2
            99005 FORMAT(2(" Element", I4, ", Value:", F8.3, " Time offset", I6, ",  has a" // &
                  " date of ", A, &
                  ", and time ", A, /))
            Istat = 30
            GOTO 400
         END IF
      END DO
   END IF
   !
   CALL zupath(Cpath, ibpart, iepart, ilpart, Istat)
   !
   IF (Istat == 0) CALL zirbeg(Ifltab, juls, Cpath(ibpart(5):iepart(5)), iyr, imon, iday, iblock, &
         minblk, incblk)
   !
   IF ((iblock <= 0) .OR. (Istat/=0)) THEN
      !
      WRITE(MUnit, 99006) Cpath
      99006 FORMAT(" -----DSS*** ZSITS:  Error - Unable to ", &
            " Recognize Pathname as Irregular Time-Series", /, " Pathname: ", A)
      Istat = 24
      GOTO 400
   ELSE
      !
      !     Get starting date of first block
      jul = iymdjl(iyr, imon, iday)
      cpath1 = Cpath(1:ibpart(4) - 1) // "01JAN1900/" // Cpath(ibpart(5):iepart(6) + 1)
      CALL chrlnb(cpath1, npath)
   END IF
   !
   !     Major loop through time blocks
   !
   100 julsb = jul
   lclear = .FALSE.
   !     Form the pathname
   CALL juldat(jul, 104, cdate, n)
   cpath1(ibpart(4):ibpart(4) + 8) = cdate
   !
   !     Get starting date of subsequent blocks
   CALL zincbk(iblock, jul, iyr, imon, iday)
   !
   !     Get starting and ending dates of existing data block
   juleb = jul - 1
   !
   !     If data is to be replaced and times encompass entire
   !     block--don't read, just replace block
   IF (Inflag == 1) THEN
      IF ((juls < julsb) .AND. (jule >= jul)) GOTO 200
   END IF
   !
   CALL zreadx(Ifltab, cpath1, INtbuf, NIBUFF, nihead, ichead, 0, j, Iuhead, 0, n, BUff, KLBUFF, &
         nda, 2, lf)
   !
   IF (lf) THEN
      !
      !     Check that the buffer size is large enough.
      IF (nda > KLBUFF) THEN
         !
         WRITE(MUnit, 99007) cpath1, nda, KLBUFF
         99007 FORMAT(/, " ***** ERROR - ZSITS;  The Buffer Array is not", &
               " Large Enough to Read Record", /, " Record: ", A, /" Buffer Size Required:", I6, &
               "  Size Provided", I6/)
         Istat = 21
         GOTO 400
      ELSE
         !
         !     Found data
         !
         ibsize = INtbuf(1)
         npairs = INtbuf(2)
         !     IF (IBSIZE.LE.0)OR (NPAIRS.LE.0) THEN ???
         CALL zinqir(Ifltab, "QUAL", cscrat, nqual)
         IF (nqual == 1) THEN
            lqual = .TRUE.
         ELSE
            lqual = .FALSE.
         END IF
         !
         IF ((Lsqual) .AND. (.NOT.lqual)) THEN
            DO i = npairs, 1, -1
               ilbuff(i * 3) = 0
               ilbuff(i * 3 - 1) = ilbuff(i * 2)
               ilbuff(i * 3 - 2) = ilbuff(i * 2 - 1)
            END DO
            lqual = .TRUE.
         END IF
         !
         IF (lqual) THEN
            imult = 3
         ELSE
            imult = 2
         END IF
         !
         !
         !     ----- REPLACE DATA -----
         !
         IF (Inflag == 1) THEN
            !
            !     There are 6 possible cases for replacing data:
            !
            !    Block read          Block to be stored
            !
            !                                                     ____
            !                                                    |    |
            !                                             ____   | 6  |
            !                                     ____   |    |  |    |
            !                                    |    |  | 5  |  |____|
            !    ______  ........................|....|..|....|............
            !   |      |                         |    |  |    |
            !   |      |                  ____   |    |  |____|
            !   |      |                 |    |  | 4  |
            !   | Read |                 | 3  |  |    |
            !   |      |          ____   |    |  |    |
            !   |      |         |    |  |____|  |    |
            !   |______| ........|....|..........|....|....................
            !             ____   | 2  |          |    |
            !            |    |  |    |          |____|
            !            | 1  |  |    |
            !            |    |  |____|
            !            |____|
            !
            !
            !
            !
            !     Locate dates in block read
            !
            IF (MLevel >= 9) WRITE(MUnit, 99008) npairs, ibsize
            99008 FORMAT(" RECORD READ; NPAIRS, IBSIZE = ", 2I8)
            !
            !     Check to see if data starts beford this block
            IF (ipos > 1) THEN
               ibeg = 1
               GOTO 120
            END IF
            !
            !
            !     Is this a case #1?
            n = ((npairs - 1) * imult) + 1
            jtime = ilbuff(n)
            !     ###### CASE 1 ######
            !     Is the current time > than the last value read?
            IF (ictime(Ibdate, Itimes(ipos), julsb, jtime) > 0) THEN
               !     Data occurs after last piece of data read
               !     Add data to the end of BUFF
               IF (MLevel >= 9) WRITE(MUnit, *) "AT Statement 215"
               !
               105 IF (ictime(Ibdate, Itimes(ipos), juleb, i1440) > 0) GOTO 300
               !
               !     Check to see if first or last data to be removed (-902.)
               IF (Values(ipos) == -902.0) THEN
                  IF ((ipos == 1) .OR. (ipos == nvals)) GOTO 110
               END IF
               !
               npairs = npairs + 1
               n = ((npairs - 1) * imult) + 1
               IF ((n + 1) >= KLBUFF) GOTO 500
               i6 = julsb - Ibdate
               ilbuff(n) = Itimes(ipos) - (i6 * i1440)
               BUff(n + 1) = Values(ipos)
               IF (lqual) THEN
                  IF (Lsqual) THEN
                     ilbuff(n + 2) = Jqual(ipos)
                  ELSE
                     ilbuff(n + 2) = 0
                  END IF
               END IF
               !
               110 ipos = ipos + 1
               IF (ipos <= nvals) GOTO 105
               GOTO 300
            END IF
            !     ######  ######
            !
            !
            !     Locate beginning position of dates() in BUFF
            DO j = 1, npairs
               ibeg = j
               n = ((j - 1) * imult) + 1
               jtime = ilbuff(n)
               IF (ictime(Ibdate, Itimes(ipos), julsb, jtime) <= 0) GOTO 120
            END DO
            !
            !     Data beings prior to or in the middle of BUFF
            !     Case 2, 3, or 4
            IF (MLevel >= 9) WRITE(MUnit, *) "AT Statement 250"
            !     Is the last value to be stored .ge. the last value read?
            120 n = ((npairs - 1) * imult) + 1
            jtime = ilbuff(n)
            IF (ictime(Ibdate, Itimes(nvals), julsb, jtime) < 0) THEN
               !     Data occurs in the middle of BUFF (i.e., does
               !     not go beyond the end of BUFF)
               !
               !     Obtain the location (in BUFF) of the last piece of data
               Loop_1_1: DO j = ibeg, npairs
                  iend = j
                  n = ((j - 1) * imult) + 1
                  jtime = ilbuff(n)
                  IF (ictime(Ibdate, Itimes(nvals), julsb, jtime) < 0) EXIT Loop_1_1
               END DO Loop_1_1
               !
               !     IMPOSSIBLE?????
               !
               !     ##### CASE 3, 5, 6 ######
               IF (MLevel >= 9) WRITE(MUnit, *) "AT Statement 310"
               !
               !     Increase or decrease space in BUFF to allow for new data
               j = nvals - ipos + 1
               k = iend - ibeg
               ndown = j - k
               IF ((ipos == 1) .AND. (Values(ipos) == -902.0)) ndown = ndown - 1
               IF ((Values(nvals) == -902.0) .AND. (nvals > 0)) ndown = ndown - 1
               IF (ndown < 0) lclear = .TRUE.
               npairs = npairs + ndown
               IF (npairs * imult > KLBUFF) GOTO 500
               CALL zirdow(ibeg, npairs, ndown, imult, BUff)
               !
               !     Insert new data into BUFF
               iend = iend + ndown - 1
               !     Should we delete the first data value (set to -902.)?
               IF ((ipos == 1) .AND. (Values(ipos) == -902.0)) ipos = ipos + 1
               IF ((iend == nvals) .AND. (Values(nvals) == -902.0)) iend = iend - 1
               IF (MLevel >= 9) WRITE(MUnit, *) "AT DO 320"
               DO k = ibeg, iend
                  n = ((k - 1) * imult) + 1
                  i6 = julsb - Ibdate
                  ilbuff(n) = Itimes(ipos) - (i6 * i1440)
                  BUff(n + 1) = Values(ipos)
                  IF (lqual) THEN
                     IF (Lsqual) THEN
                        ilbuff(n + 2) = Jqual(ipos)
                     ELSE
                        ilbuff(n + 2) = 0
                     END IF
                  END IF
                  ipos = ipos + 1
               END DO
               !
               GOTO 300
               !
               !     Times encompass entire block read (Case 4)
            ELSE IF (ibeg/=1) THEN
               !
               !     Data is to be replaced in later part of
               !     block read  through the end of BUFF)
               !
               !     ###### CASE 2 ######
               IF (MLevel >= 9) WRITE(MUnit, *) "AT DO 290"
               !     Insert new data into BUFF
               !     Is the first value just a flag for the end of the time window?
               IF ((ipos == 1) .AND. (Values(ipos) == -902.0)) ipos = ipos + 1
               jpos = ipos
               DO i = jpos, nvals
                  IF (ictime(Ibdate, Itimes(ipos), juleb, i1440) > 0) GOTO 300
                  npairs = ibeg
                  n = ((ibeg - 1) * imult) + 1
                  IF (n + 1 >= KLBUFF) GOTO 500
                  i6 = julsb - Ibdate
                  ilbuff(n) = Itimes(ipos) - (i6 * i1440)
                  BUff(n + 1) = Values(ipos)
                  IF (lqual) THEN
                     IF (Lsqual) THEN
                        ilbuff(n + 2) = Jqual(ipos)
                     ELSE
                        ilbuff(n + 2) = 0
                     END IF
                  END IF
                  ibeg = ibeg + 1
                  ipos = ipos + 1
               END DO
               !
               !     Is the last value just a flag for the end of the time window?
               IF (Values(nvals) == -902.0) npairs = npairs - 1
               GOTO 300
               !
               !     #####  ######
               !
            END IF
            !
         ELSE
            !
            !     ----- MERGE DATA -----
            !
            ibeg = 1
            !
            !     If we are only adding data to end, speed up by not searching BUFF
            n = ((npairs - 1) * imult) + 1
            !
            !     ######  ######
            !
            jtime = ilbuff(n)
            IF (ictime(Ibdate, Itimes(ipos), julsb, jtime) <= 0) THEN
               Loop_1_2: DO
                  !
                  !     Loop through block read, replacing and inserting data
                  !
                  !     If date is GREATER than current BUFF date:
                  !     Loop back and compare next BUFF date)
                  n = ((ibeg - 1) * imult) + 1
                  jtime = ilbuff(n)
                  IF (ictime(Ibdate, Itimes(ipos), julsb, jtime) > 0) THEN
                     IF (ictime(Ibdate, Itimes(ipos), juleb, i1440) > 0) GOTO 300
                     ibeg = ibeg + 1
                     IF (ibeg <= npairs) CYCLE
                     EXIT Loop_1_2
                  END IF
                  !
                  !     If date is LESS than current BUFF date:
                  !     Move dates and values in BUFF down one (after this spot)
                  !     to allow for the new piece of data to be added here
                  n = ((ibeg - 1) * imult) + 1
                  jtime = ilbuff(n)
                  IF (ictime(Ibdate, Itimes(ipos), julsb, jtime) < 0) THEN
                     npairs = npairs + 1
                     IF (npairs * imult > KLBUFF) GOTO 500
                     CALL zirdow(ibeg, npairs, 1, imult, BUff)
                  END IF
                  !
                  !     Insert new date and value here (or replace if equal)
                  n = ((ibeg - 1) * imult) + 1
                  IF (n + 1 >= KLBUFF) GOTO 500
                  i6 = julsb - Ibdate
                  ilbuff(n) = Itimes(ipos) - (i6 * i1440)
                  BUff(n + 1) = Values(ipos)
                  IF (lqual) THEN
                     IF (Lsqual) THEN
                        ilbuff(n + 2) = Jqual(ipos)
                     ELSE
                        ilbuff(n + 2) = 0
                     END IF
                  END IF
                  !
                  ipos = ipos + 1
                  !
                  IF (ipos > nvals) GOTO 300
               END DO Loop_1_2
            END IF
            !
            !     The remainder of the data occurs at the end of the block
            !     (or into the next block)
            Loop_1_3: DO WHILE (ictime(Ibdate, Itimes(ipos), juleb, i1440) <= 0)
               !
               npairs = npairs + 1
               n = ((npairs - 1) * imult) + 1
               IF (n + 1 >= KLBUFF) GOTO 500
               i6 = julsb - Ibdate
               ilbuff(n) = Itimes(ipos) - (i6 * i1440)
               BUff(n + 1) = Values(ipos)
               IF (lqual) THEN
                  IF (Lsqual) THEN
                     ilbuff(n + 2) = Jqual(ipos)
                  ELSE
                     ilbuff(n + 2) = 0
                  END IF
               END IF
               !
               ipos = ipos + 1
               IF (ipos > nvals) EXIT Loop_1_3
            END DO Loop_1_3
            GOTO 300
            !
         END IF
      END IF
   END IF
   !
   !     Block does not exist (or data to be replaced fully encompasses
   !     block just read) -- create entirely new block to write
   !     ###### CASE 4 ######
   !
   200 lqual = Lsqual
   IF (lqual) THEN
      imult = 3
   ELSE
      imult = 2
   END IF
   lclear = .TRUE.
   !     Check to see if first or last data to be removed (-902.)
   IF ((ipos == 1) .AND. (Values(ipos) == -902.0)) ipos = ipos + 1
   IF ((Values(nvals) == -902.0) .AND. (nvals > 0)) nvals = nvals - 1
   IF (ipos > nvals) GOTO 400
   !
   !     Look for ending position of data
   IF (MLevel >= 9) WRITE(MUnit, *) "AT DO 510"
   DO i = 1, nvals
      !
      IF (ictime(Ibdate, Itimes(ipos), juleb, i1440) > 0) THEN
         npairs = i - 1
         GOTO 300
      END IF
      !
      n = ((i - 1) * imult) + 1
      IF (n + 1 >= KLBUFF) GOTO 500
      i6 = julsb - Ibdate
      ilbuff(n) = Itimes(ipos) - (i6 * i1440)
      BUff(n + 1) = Values(ipos)
      IF (lqual) ilbuff(n + 2) = Jqual(ipos)
      !
      ipos = ipos + 1
      IF (ipos > nvals) THEN
         npairs = i
         GOTO 300
      END IF
   END DO
   !
   npairs = nvals
   !
   !
   !     Is there any data to this block?
   300 IF (npairs > 0) THEN
      !
      !     Determine block size of this record
      jbsize = ibsize
      IF (npairs <= minblk) THEN
         ibsize = minblk
      ELSE
         k = (npairs - minblk) / incblk
         ibsize = minblk + ((k + 1) * incblk)
      END IF
      IF (jbsize/=ibsize) lclear = .TRUE.
      !
      !
      IF (MLevel >= 9) WRITE(MUnit, 99009) npairs, ibsize
      99009 FORMAT(T5, "NUMBER OF PAIRS THIS RECORD = ", I5, " BLOCK SIZE =", I5)
      !
      !     Clear out 'null data' area (between NPAIRS and IBSIZE)
      IF (lclear) THEN
         nda = ibsize * imult
         k = (npairs * imult) + 1
         DO i = k, nda
            ilbuff(i) = 0
         END DO
      END IF
      !
      !     Move header information into arguments
      INtbuf(1) = ibsize
      INtbuf(2) = npairs
      INtbuf(3) = julsb
      !     Relative time of last data value
      INtbuf(4) = ilbuff((npairs * imult) - 1)
      INtbuf(5) = 0
      cscrat = Cunits
      CALL chrhol(cscrat, 1, 8, INtbuf(6), 1)
      cscrat = Ctype
      CALL chrhol(cscrat, 1, 8, INtbuf(8), 1)
      nihead = 9
      !
      !     Write data to DSS
      itype = 110
      CALL zset("TYPE", " ", itype)
      NLdata = npairs
      IF (lqual) CALL zset("QUAL", "ON", 1)
      nda = ibsize * imult
      CALL zwritx(Ifltab, cpath1, npath, INtbuf, nihead, 0, 0, Iuhead, Nuhead, BUff, nda, 110, 0, &
            ist, lf)
   END IF
   ! *********************************************************************
   !
   !     Have we reached the end time yet?
   !     IF (IPOS.GT.NVALS) GO TO 800
   !
   !     Go read next record
   IF (jule >= jul) GOTO 100
   !
   !     Finished
   400 IF ((nvals == 0) .AND. (Istat == 0)) Istat = 4
   IF (MLevel >= 9) WRITE(MUnit, 99010) nvals, Istat
   99010 FORMAT(T5, "----- Exiting ZSITS; Values Written:", I5, ",  Status:", I4)
   RETURN
   !
   !     Error conditions
   !     Not enough buffer space to write record to DSS
   500 WRITE(MUnit, 99011) cpath1, KLBUFF
   99011 FORMAT(/, " ***** ERROR - ZSITS;  Buffer size not large enough", &
         " to store this amount of data *****", /, " Pathname: ", A, /, " Buffer Size:", I6, &
         /)
   Istat = 21
   GOTO 400
   !
END SUBROUTINE zsitsx
