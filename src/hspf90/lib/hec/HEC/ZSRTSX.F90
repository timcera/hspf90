SUBROUTINE zsrtsx(Ifltab, Cpath, Cdate, Ctime, Nvals, Values, Jqual, Lqual, Cunits, Ctype, Iuhead, &
      Nuhead, Iplan, Jcomp, Basev, Lbasev, Ldhigh, Nprec, Istat)

   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssts_state, ONLY: ilbuff, &
         intbuf, &
         buff, &
         int32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         kfsize, &
         kreado, &
         kiqual, &
         kbainf, &
         kicomp, &
         kbsadd, &
         kinpat, &
         kipath, &
         kiadat, &
         kindat, &
         kiver, &
         kiaihe, &
         kiache, &
         kinche, &
         kiauhe, &
         kcompn
   USE hec_zdssnz_state, ONLY: ninfo, &
         nldata, &
         icomp, &
         iqual
   USE hec_zdssiz_state, ONLY: ipnbin, &
         info, &
         info_real, &
         jpnbin, &
         nppwrd, &
         npmwrd, &
         itype
   USE hec_zdssmz_state, ONLY: l80col, &
         munit, &
         mlevel
   USE hec_zdsslz_state, ONLY: lwrite, &
         lprotc, &
         ltol, &
         tol
   USE hec_zdssdc_state, ONLY: kdch, &
         ndch, &
         idch, &
         idch_real, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   CHARACTER(*) :: Cdate
   CHARACTER(*) :: Ctime
   INTEGER, INTENT(IN) :: Nvals
   REAL, INTENT(OUT), DIMENSION(*) :: Values
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Jqual
   LOGICAL, INTENT(INOUT) :: Lqual
   CHARACTER(*), INTENT(IN) :: Cunits
   CHARACTER(*), INTENT(IN) :: Ctype
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(IN) :: Nuhead
   INTEGER, INTENT(INOUT) :: Iplan
   INTEGER, INTENT(IN) :: Jcomp
   REAL, INTENT(OUT) :: Basev
   LOGICAL, INTENT(IN) :: Lbasev
   LOGICAL, INTENT(IN) :: Ldhigh
   INTEGER, INTENT(IN) :: Nprec
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   REAL :: base
   CHARACTER(12) :: cdate1, cdate2
   CHARACTER(32), DIMENSION(6) :: cpart
   CHARACTER(20) :: cscrat
   CHARACTER(4) :: ctime1, ctime2
   CHARACTER(88) :: ctpath
   CHARACTER(80) :: ctspat
   INTEGER :: i, iacomp, iblock, iday, ierr, ietime, ifcomp, iflag, imon, ipos, ircomp, ist, &
         istime, iyr, jdata, jday, jhead, jmon, jstat, jyr, n, nbytes, ncda, nchead, nda, &
         ndata, ndate1, ndate2, nday, nihead, np, npath, npre, nrb, nstart, ntdata, ntspat, &
         nuh, numdat
   INTEGER(KIND=INT32) :: iadd, ifunit, intl, iofset, jul, julast, jule, juls, julsd, nelms
   INTEGER, EXTERNAL :: idaywk, ihm2m, inctim, m2ihm, nopers
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   LOGICAL :: lbase, lerr, lfound, lhigh, lprot2, lqread, lreadd, luprts
   INTEGER, DIMENSION(6) :: npart
   EXTERNAL chrhol, chrlnb, datjul, dcreal, dureal, hol2ch, juldat, ymddat, zbdump, zbegdt, &
         zcheck, zerror, zgetci, zgintl, zgtrec, zincbk, zinqir, zmovbk, zmultu, znwrit, &
         zofset, zowrit, zpath, zptrec, zufpn, zuprts

   !
   ! End of declarations
   !

   !     Z-Store Regular interval Time-Series data
   !     Data is stored according to the
   !     time window set from CDATE/CTIME and NVALS.

   !     Input:
   !        IFLTAB:  Working DSS array used in ZOPEN call.  Must be
   !                 be dimensioned as INTEGER with 1200 words
   !        CPATH:   Pathname of the data to be stored.  The "D" part
   !                 is ignored.  CPATH sould be declared as
   !                 CHARACTER*80.
   !        CDATE:   Beginning date of the time window.  This may be
   !                 a standard military style date (e.g. 01MAR74).
   !        CTIME:   Beginning time of the time window.  This must be
   !                 a standard 24 hour clock time (e.g. 1630).  Any
   !                 time offset is implied by this date and time.
   !                 CTIME should be declared as CHARACTER*4.
   !        NVALS:   The number of data values to store.  This number
   !                 defines the end of the time window.
   !        VALUES:  The data to be stored.
   !        CUNITS:  Character string containing the units of the data.
   !                 CUNITS must be declared CHARACTER*8
   !        CTYPE:   Character string containing the type of the data
   !                 (e.g., PER-AVER).  CTYPE must be declared CHARACTER*8
   !        IPLAN:   A flag indicating if existing data should be written
   !                 over or not:
   !                 IPLAN = 0  Always replace data.
   !                 IPLAN = 1  Only replace missing data.
   !                 IPLAN = 4  Do not allow a missing input data to
   !                            replace a valid data piece.
   !     Output:
   !        ISTAT:   Integer status parameter, indicating the
   !                 successfullness of the data storage.
   !                 ISTAT = 0  All ok.
   !                 ISTAT = 4  All missing data flags - no data stored
   !                            unless IPLAN set to 2.
   !                 ISTAT > 9  Illegal call to ZSRTS

   !     Written by Bill Charley at HEC, 1987.

   !     DIMENSION STATEMENTS

   !     Argument Dimensions

   !     INTEGER*6 IFLTAB(*), IUHEAD(*), IADD, JQUAL(*)
   !     INTEGER IFLTAB(*), IUHEAD(*), JQUAL(*)

   !     Local Dimensions

   !ADD C.ZDSSTS

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSDC

   nstart = 1
   Istat = 0
   lprot2 = LProtc

   CALL zinqir(Ifltab, "UNIT", cdate1, ifunit)

   !     If a debug level is on, print out information
   IF (MLevel >= 7) THEN
      WRITE(MUnit, 99001) ifunit, Iplan
      99001 FORMAT(t10, "----- Enter ZSRTS for unit", i3, " -----", /, t10, "      IPLAN: ", i4)
   END IF

   !     IF (IFLTAB(1).EQ.4) THEN
   !     CALL ZSRTS ( IFLTAB, CPATH, CDATE, CTIME, NVALS, VALUES,
   !    * CUNITS, CTYPE, IPLAN, ISTAT)
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZSRTSX", 0, Ifltab(1), " ", 0, " ", 0)
   WRITE(*, *) Ifltab(1)

   !     Are we in a read only state?
   IF (Ifltab(KReado) == 1) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99002) Cpath
      99002 FORMAT(" -----DSS---ZSRTSX:  ERROR;  File has Read Access Only", /, " Pathname: ", a)
      Istat = 30
      GOTO 800
   ELSE

      !     Unform the pathname
      DO i = 1, 6
         cpart(i) = " "
      END DO
      CALL chrlnb(Cpath, npath)
      IF ((npath > 80) .OR. (npath <= 1)) GOTO 400
      CALL zufpn(cpart(1), npart(1), cpart(2), npart(2), cpart(3), npart(3), cpart(4), npart(4), &
            cpart(5), npart(5), cpart(6), npart(6), Cpath, npath, ierr)
      IF (ierr/=0) GOTO 400

      IF (MLevel >= 7) THEN
         WRITE(MUnit, 99003) Cpath(1:npath), npath
         99003 FORMAT(" Pathname: ", a, /, " Length:", i3)
         IF (MLevel >= 8) THEN
            cscrat = "ABCDEF"
            WRITE(MUnit, 99004)(cscrat(i:i), npart(i), cpart(i), i = 1, 6)
            99004 FORMAT(t10, "Lengths and contents of the pathname parts:", &
                  6(/, t14, "Part ", a, " Length: ", i2, "   Contents: ", a))
            WRITE(MUnit, 99005) Jcomp, Ldhigh, Nprec, Lbasev, Basev
            99005 FORMAT(t5, "Compression:", i3, ", Size:", l2, ", Precision:", i3, ", Base:", l2, &
                  2X, &
                  f8.2)
         END IF
      END IF

      !     If the compression flag is set to zero (use default compression),
      !     see if the file has this data type to be compressed
      base = Basev
      lbase = Lbasev
      lhigh = Ldhigh
      npre = Nprec
      IF (Jcomp == 0) THEN
         IF (Ifltab(KCompn) > 0) THEN
            CALL zgetci(Ifltab, cpart, ifcomp, base, lbase, lhigh, npre)
            IF (MLevel >= 8) THEN
               WRITE(MUnit, 99006) ifcomp, lhigh, npre, lbase, base
               99006 FORMAT(t5, "File Compression:", i3, ", Size:", l2, ", Precision:", i3, "," // &
                     " Base:", &
                     l2, 2X, f8.2)
            END IF
         ELSE
            ifcomp = 0
         END IF
      END IF

      !     Determine the time interval, in minutes
      i = 1
      CALL zgintl(intl, cpart(5), numdat, i)
      IF (i < 0) THEN

         IF (MLevel >= 1) WRITE(MUnit, 99007) cpart(5), intl, Cpath
         99007 FORMAT(/, " *****DSS*** ZSRTS:  FATAL ERROR  - NON-STANDARD TIME", " INTERVAL", /, &
               " Interval: ", a, 2X, i8, /, " Pathname: ", a, /)
         Istat = 12
         GOTO 800

         !     Check that a positive number of data was requested
      ELSE IF (Nvals <= 0) THEN

         IF (MLevel >= 1) WRITE(MUnit, 99008) Nvals, Cpath
         99008 FORMAT(/, " *****DSS*** ZSRTS:  FATAL ERROR  - NUMBER OF VALUES", &
               " TO STORE IS LESS THAN 1", /, " NVALS: ", i8, /, " Pathname: ", a, /)
         Istat = 11
         GOTO 800
      ELSE

         !     Get time window
         CALL datjul(Cdate, juls, ierr)
         IF (ierr/=0) THEN

            IF (MLevel >= 1) WRITE(MUnit, 99009) Cdate, juls, Cpath
            99009 FORMAT(/, " *****DSS*** ZSRTS:  FATAL ERROR  - ILLEGAL STARTING", " DATE" // &
                  " SPECIFIED", &
                  /, " Date: ", a, 3X, i8, /, " Pathname: ", a, /)
            Istat = 15
            GOTO 800
         ELSE
            istime = ihm2m(Ctime)
            IF (istime == 0) THEN
               juls = juls - 1
               istime = 1440
            END IF

            !     Check for an illegal starting time
            IF ((istime < 0) .OR. (istime > 1440)) THEN

               IF (MLevel >= 1) WRITE(MUnit, 99010) Ctime, istime, Cpath
               99010 FORMAT(/, " *****DSS*** ZSRTS:  FATAL ERROR  - ILLEGAL STARTING", &
                     " TIME SPECIFIED", /, " Time: ", a, 3X, i8, /, " Pathname: ", a, /)
               Istat = 15
               GOTO 800
            ELSE
               !     If the time is not on the standard boundaries, adjust it
               !     and determine the time offset, in minutes.
               CALL zofset(juls, istime, intl, 1, iofset)
               !     Compute the ending time from the number of values
               i = inctim(intl, 0, Nvals - 1, juls, istime, jule, ietime)

               IF (MLevel >= 7) THEN
                  WRITE(MUnit, 99011) intl, Nvals
                  99011 FORMAT(t10, "Time Window set.  Interval:", i6, "  Number of", " data" // &
                        " values:", &
                        i7)
                  CALL juldat(juls, 1, cdate1, ndate1)
                  CALL juldat(jule, 1, cdate2, ndate2)
                  i = m2ihm(istime, ctime1)
                  i = m2ihm(ietime, ctime2)
                  WRITE(MUnit, 99012) cdate1(1:ndate1), ctime1, juls, istime, cdate2(1:ndate2), &
                        ctime2, jule, ietime, iofset
                  99012 FORMAT(t10, "Starting date and time:  ", a, 2X, a, "  (", i7, i5, ")", /, &
                        t10, &
                        "Ending   date and time:  ", a, 2X, a, "  (", i7, i5, ")", /, t10, &
                        "Input time offset:", i7)
                  WRITE(MUnit, 99013) LTol, TOl
                  99013 FORMAT(t10, "Tolerance Set: ", l1, ",   Tolerance:", f12.9)
               END IF

               !     Comupute a flag to send to ZMOVBK based upon IPLAN
               iflag = 1
               IF (Iplan == 1) THEN
                  iflag = -1
               ELSE IF (Iplan == 4) THEN
                  iflag = -4
               END IF

               !     Obtain the date of the first block
               CALL zbegdt(juls, intl, iyr, imon, iday, iblock)
               julsd = iymdjl(iyr, imon, iday)

               !     Get the date of the last block
               CALL zbegdt(jule, intl, jyr, jmon, jday, iblock)
               julast = iymdjl(jyr, jmon, jday)

               !     Lock the file for multiple user access
               CALL zmultu(Ifltab, .TRUE.)

               !     Loop, reading data blocks, changing the D (date)
               !     part of the pathname each time

               cdate1 = " "
            END IF
         END IF
      END IF
   END IF
   !     Get the new D (Date) part
   100 CALL ymddat(iyr, imon, iday, 104, cdate1, ndate1, ierr)
   IF (ierr/=0) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99014) cdate1, iyr, imon, iday, Cpath
      99014 FORMAT(/, " *****DSS*** ZSRTS:  FATAL ERROR  - UNABLE TO GENERATE", " BLOCK DATE", /, &
            " Date: ", a, 3X, 3I8, /, " Pathname: ", a, /)
      Istat = 15
      GOTO 800
   ELSE
      julsd = iymdjl(iyr, imon, iday)

      ctspat = " "
      CALL zpath(cpart(1), cpart(2), cpart(3), cdate1(1:ndate1), cpart(5), cpart(6), ctspat, &
            ntspat)

      !     Get the time of the next data block
      CALL zincbk(iblock, jul, iyr, imon, iday)

      IF (intl == 10080) THEN
         !     Weekly data.  Set so that the data is always on
         !     Saturday at 2400 hours.
         nday = idaywk(jul)
         jul = jul - nday + 1
         nday = idaywk(julsd)
         julsd = julsd - nday + 1
      END IF

      !     See if we need to read this record (does the time window
      !     completely span this record, and IPLAN = 0)
      IF ((juls < julsd) .AND. (jule > jul) .AND. (Iplan == 0) .AND. (.NOT.LTol)) THEN
         lreadd = .FALSE.
         IF (MLevel >= 8) WRITE(MUnit, 99015)
         99015 FORMAT(t10, "Bypass Read because time window spans entire block")
      ELSE
         lreadd = .TRUE.
      END IF

      !     Check to see if the data record already exists.
      LWrite = .TRUE.
      CALL zcheck(Ifltab, ctspat, ntspat, jhead, jdata, lfound)
      IF (MLevel >= 8) THEN
         WRITE(MUnit, 99016) lfound, ctspat
         99016 FORMAT(t10, "After ZCHECK, Record found:", l2, /, t10, "Pathname: ", a)
         IF (lfound) WRITE(MUnit, 99017) jdata, jhead
         99017 FORMAT(t10, "Number of data:", i5, "  Header length:", i4)
      END IF

      IF (lfound) THEN

         IF (lprot2) THEN
            IF (MLevel >= 2) WRITE(MUnit, 99018) ctspat(1:ntspat)
            99018 FORMAT(" -----DSS---ZSRTSX:  Write Protection for Existing", &
                  " Record (no data written)", /, " Pathname: ", a)
            GOTO 200
         END IF

         !     Get Information Block
         iadd = IPnbin(JPnbin + NPpwrd + KBainf)
         WRITE(*, *) "ifltab= ", Ifltab(1), Ifltab(2), Ifltab(3), Ifltab(4), Ifltab(5)
         WRITE(*, *) "REAL(info)= ", real(INfo)
         WRITE(*, *) "ninfo + nppwrd= ", NInfo + NPpwrd
         WRITE(*, *) "iadd= ", iadd
         CALL zgtrec(Ifltab, INfo_real, NInfo + NPpwrd, iadd, .TRUE.)
         !     Double Check that this is the correct pathname
         WRITE(*, *) "ntspat, info(kinpat)", ntspat, INfo(KInpat)
         IF (ntspat/=INfo(KInpat)) GOTO 500
         CALL hol2ch(INfo(KIpath), ctpath, NPmwrd)
         IF (ctspat(1:ntspat)/=ctpath(1:ntspat)) GOTO 500
         !     Is the record compressed?
         ircomp = INfo(NPpwrd + KIcomp)
         !     Does the record use data quality flags?
         IF (INfo(NPpwrd + KIqual) > 0) THEN
            lqread = .TRUE.
         ELSE
            lqread = .FALSE.
         END IF
      ELSE
         ircomp = 0
         lreadd = .FALSE.
         lqread = .FALSE.
      END IF

      !     Determine the compression scheme to use (if any)
      IF (Jcomp/=0) THEN
         iacomp = Jcomp
         !     The compression scheme of the data read overides the file default
      ELSE IF (ircomp == 0) THEN
         iacomp = ifcomp
      ELSE
         iacomp = ircomp
      END IF

      !     Quality and data compression are mutually exclusive;
      !     If LQUAL is true, turn off data compression
      IF (Lqual .OR. lqread) iacomp = 0

      !     Be sure we have enough buffer space to use data compression
      !     (can't use data compression with 1 min data!)
      IF ((iacomp/=0) .AND. (numdat > 744)) THEN
         IF (MLevel >= 2) WRITE(MUnit, 99019) ctspat(1:ntspat)
         99019 FORMAT(" -----DSS---ZSRTSX:  Unable to compress data with", &
               " this time interval;", &
               /, &
               " Pathname: ", a)
         iacomp = 0
      END IF

      !     Determine if we can use the subroutine ZUPRTS to store
      !     the data.  This subroutine is faster than the alternative
      !     and is meant to store a small amount of data in an
      !     already existing recrod:
      luprts = .TRUE.
      !     Can't use if the record does not exist
      IF (.NOT.lfound) luprts = .FALSE.
      !     Can't use if data compression is on
      IF (ircomp > 0) luprts = .FALSE.
      IF (iacomp > 0) luprts = .FALSE.
      !     Can't use if we need to rearange data
      IF (Lqual .NEQV. lqread) luprts = .FALSE.
      !     Can't use if we need to change the user header
      IF (jhead/=Nuhead) THEN
         IF (Nuhead/=-1) luprts = .FALSE.
      END IF

      !     Do we need to read data currently on the disk?
      IF ((lreadd) .AND. (.NOT.luprts)) THEN
         !     If compression is on, and we are not replacing the entire
         !     block, read the record and uncompress the data set
         IF (ircomp > 0) THEN
            !     Read the compression header
            NDch = INfo(NPpwrd + KInche)
            CALL zgtrec(Ifltab, IDch_real, NDch, INfo(NPpwrd + KIache), .TRUE.)
            !     Read the compressed data
            ncda = INfo(NPpwrd + KIndat)
            CALL zgtrec(Ifltab, BUff(745), ncda, INfo(NPpwrd + KIadat), .FALSE.)
            !     Uncompress the data
            nelms = -1
            NDch = NDch * 2
            CALL dureal(BUff(1), 745, 1, nelms, BUff(745), ncda, 745, IDch, NDch, ist)
            IF (ist/=0) GOTO 700
            !     NEED TO GET OTHER COMPRESSION INFORMATION HERE !!!!!!!!!!!!!!!!!!
            !     (EG BASE NPREC, ETC!!!)
         ELSE
            !     Read the data for ZMOVBK
            nda = INfo(NPpwrd + KIndat)
            CALL zgtrec(Ifltab, BUff, nda, INfo(NPpwrd + KIadat), .FALSE.)
         END IF
      END IF

      !     Compute the logical amount of data to be stored
      ndata = nopers(intl, 0, julsd, 0, jul, 0)
      NLdata = ndata
      ntdata = ndata
      IF ((Lqual) .OR. (lqread)) ntdata = ndata * 2

      !     If no data was read, fill BUFF with missing data flag (-901.0)
      IF (.NOT.lfound) THEN
         IF (Lqual) THEN
            DO i = 1, ntdata, 2
               BUff(i) = -901.0
               BUff(i + 1) = 0.0
            END DO
         ELSE
            DO i = 1, ndata
               BUff(i) = -901.0
            END DO
         END IF
         !     If quality flags are to be added to a block without them,
         !     expand the block for them
      ELSE IF ((Lqual) .AND. (.NOT.lqread)) THEN
         DO i = ndata, 1, -1
            ilbuff(i * 2) = 0
            ilbuff(i * 2 - 1) = ilbuff(i)
         END DO
      END IF

      !     Move data values from VALUES into BUFF
      IF (.NOT.luprts) THEN
         CALL zmovbk(Values, Jqual, Lqual, lqread, nstart, Nvals, juls, istime, intl, BUff, &
               ilbuff, ndata, julsd, jstat, iflag)
         IF (jstat/=0) THEN
            Istat = jstat
            IF (Istat >= 10) GOTO 600
         END IF
      END IF

      !     Compress the data, if a compression scheme is used
      IF (iacomp > 0) THEN

         IF (iacomp > 5) GOTO 700
         IF ((iacomp == 2) .OR. (iacomp == 3)) THEN
            IF ((npre < -6) .OR. (npre > 6)) THEN

               IF (MLevel >= 1) WRITE(MUnit, 99020) npre
               99020 FORMAT(/, " *** ERROR:  ZSRTSX;  Illegal Data Compression", &
                     " Precision Value" &
                     /, &
                     " Value:", i6, ";  Min Allowed: -6,  Max: 6")
               Istat = 52
               GOTO 800
            ELSE IF (lhigh) THEN
               nbytes = 2
            ELSE
               nbytes = 0
            END IF
         END IF

         IF (MLevel >= 9) WRITE(MUnit, 99021) iacomp, lhigh, npre, lbase, base
         99021 FORMAT(t5, "Compression Set, Scheme:", i3, ", Size:", l2, ",  Precision:", i3, &
               ", Base:", l2, 2X, f8.2)
         nelms = ntdata
         CALL dcreal(BUff, nelms, iacomp, base, lbase, nbytes, npre, BUff(745), nrb, 745, IDch, &
               nchead, KDCH, ist)
         IF (MLevel >= 9) WRITE(MUnit, 99022) nrb, nchead, ist

         !     If a combination compression scheme was unsuccessful,
         !     try compressing with just the repeat scheme.
         IF (ist/=0) THEN
            IF ((iacomp == 3) .OR. (iacomp == 5)) THEN
               iacomp = 1
               nelms = ntdata
               CALL dcreal(BUff, nelms, iacomp, base, lbase, nbytes, npre, BUff(745), nrb, 745, &
                     IDch, nchead, KDCH, ist)
               IF (MLevel >= 9) WRITE(MUnit, 99022) nrb, nchead, ist
            END IF
         END IF

         n = nrb + nchead
         IF ((ist/=0) .OR. (nrb <= 0) .OR. (n >= ntdata)) THEN
            iacomp = 0
            nchead = 0
            IF (ist == 0) ist = -1
            IF (MLevel >= 2) WRITE(MUnit, 99023) ist, ctspat(1:ntspat)
            99023 FORMAT(" -----DSS---ZSRTSX;  WARNING:  Unable to Compress", " Data.  Status:", i6&
                  , /, &
                  " Pathname: ", a)
         ELSE
            ntdata = nrb
         END IF
      ELSE
         nchead = 0
      END IF

      !     Add the Header Information
      nihead = 5
      INtbuf(1) = iofset
      cscrat = Cunits
      CALL chrhol(cscrat, 1, 8, INtbuf(2), 1)
      cscrat = Ctype
      CALL chrhol(cscrat, 1, 8, INtbuf(4), 1)

      !     Set the compression value and quality flag to be used in the write
      IComp = iacomp
      IQual = 0
      IF ((Lqual) .OR. (lqread)) IQual = 1

      !     If we are updating, and NUHEAD is -1, do not write over the
      !     the existing user header
      IF (Nuhead >= 0) THEN
         nuh = Nuhead
      ELSE
         nuh = jhead
      END IF

      !     Now reserve space in the DSS file
      IType = 100
      Ifltab(KBsadd) = Ifltab(KFsize)
      IF (.NOT.(lfound)) THEN
         !     Write a new record to the DSS file
         CALL znwrit(Ifltab, ctspat, ntspat, nihead, nchead, nuh, ntdata)
         !     If we are updating data in a record, we don't need to rewrite
         !     the entire record (i.e., not changing the number of data)
      ELSE IF (.NOT.luprts) THEN
         CALL zowrit(Ifltab, ctspat, ntspat, nihead, nchead, nuh, ntdata)
      END IF

      IType = 0

      !     Now store the header arrays
      CALL zptrec(Ifltab, INtbuf, nihead, INfo(NPpwrd + KIaihe), .FALSE.)
      IF (nchead > 0) CALL zptrec(Ifltab, IDch, nchead, INfo(NPpwrd + KIache), .FALSE.)
      IF (Nuhead > 0) CALL zptrec(Ifltab, Iuhead, Nuhead, INfo(NPpwrd + KIauhe), .FALSE.)

      !     Now store the data array

      IF (luprts) THEN
         !     We are only updating a portion of the record (already in the file)
         !     Only store the data passed to us
         CALL zuprts(Ifltab, juls, istime, intl, julsd, nstart, ndata, Nvals, Values, Jqual, &
               Lqual, Iplan, lerr)
         IF (lerr) GOTO 800
      ELSE
         IF (iacomp <= 0) THEN
            ipos = 1
         ELSE
            ipos = 745
         END IF
         CALL zptrec(Ifltab, ilbuff(ipos), ntdata, INfo(NPpwrd + KIadat), .FALSE.)
      END IF

      !     Are we done storing the data?
      LWrite = .FALSE.
      IF (MLevel >= 3) THEN
         IF (L80col) THEN
            WRITE(MUnit, 99024) ctspat(1:ntspat)
            99024 FORMAT(" --ZWRITE: ", a)
         ELSE
            WRITE(MUnit, 99025) Ifltab(KUnit), INfo(NPpwrd + KIver), ctspat(1:ntspat)
            99025 FORMAT(" -----DSS---ZWRITE Unit", i4, "; Vers.", i5, ":", 2X, a)
         END IF
      END IF
   END IF

   200 IF (nstart <= Nvals) THEN
      IF (jul <= julast) THEN

         !     Clear some space in the buffer arrays
         CALL zbdump(Ifltab, 2)

         !     Need to store more data, loop back to 100
         GOTO 100
      END IF
   END IF

   !     Done.  Exit ZSRTS.
   !     Unlock the file and dump all buffers
   300 CALL zmultu(Ifltab, .FALSE.)
   LTol = .FALSE.

   IF (MLevel >= 7) WRITE(MUnit, 99026) Nvals, Istat
   99026 FORMAT(t10, "----- Exit ZSRTS, Number of data values ", "stored:", i7, ",  Status:", i4, /)

   RETURN

   !     --- ERROR STATEMENTS ---

   400 IF (MLevel >= 1) WRITE(MUnit, 99027) npath, Cpath
   99027 FORMAT(/, " *****DSS*** ZSRTS:  FATAL ERROR  - ILLEGAL PATHNAME", " OR PATHAME LENGTH", /,&
         " Length: ", i5, /, " Pathname: ", a, /)
   Istat = 24
   GOTO 800

   500 np = INfo(KInpat)
   WRITE(*, *) "before zerror"
   WRITE(*, *) Ifltab(1), iadd, ctspat, ntspat, ctpath, np
   CALL zerror(Ifltab, 11, "ZSRTSX", 0, iadd, ctspat, ntspat, ctpath, np)
   WRITE(*, *) "after zerror"

   600 IF (MLevel >= 1) WRITE(MUnit, 99028) Istat, Cpath
   99028 FORMAT(/, " *****DSS*** ZSRTS:  FATAL ERROR  - UNABLE TO ", " STORE DATA", /, &
         " Status: ", &
         i8, /, " Pathname: ", a, /)
   GOTO 800

   700 IF (MLevel >= 1) WRITE(MUnit, 99029) iacomp
   99029 FORMAT(/, " *** ERROR:  ZSRTSX;  Illegal Data compression scheme", /, " Setting:", i6, &
         ";  Min Allowed: 0,  Max: 5")
   Istat = 51

   800 IF (MLevel >= 7) WRITE(MUnit, 99030) Istat
   99030 FORMAT(t10, "----- Exit ZSRTS, Error return; Status:", i4)
   GOTO 300
   99022 FORMAT(t5, "Compression;  NRB:", i6, "  NCHEAD:", i6, ", STATUS:", i6)

END SUBROUTINE zsrtsx
