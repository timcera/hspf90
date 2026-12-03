SUBROUTINE zrrtsx(Ifltab, Cpath, Cdate, Ctime, Nvals, Values, Jqual, Lqual, Lqread, Cunits, Ctype, &
      Iuhead, Kuhead, Nuhead, Iofset, Jcomp, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kunit, &
         kiqual, &
         kdtype, &
         kicomp, &
         kilnda, &
         kiver, &
         kiaihe, &
         kinihe, &
         kiauhe, &
         kinuhe
   USE hec_zdssiz_state, ONLY: info, &
         nppwrd
   USE hec_zdssmz_state, ONLY: l80col, &
         munit, &
         mlevel
   USE hec_zdssts_state, ONLY: intbuf, &
         int32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   CHARACTER(*) :: Cdate
   CHARACTER(*) :: Ctime
   INTEGER, INTENT(OUT) :: Nvals
   REAL, INTENT(INOUT), DIMENSION(*) :: Values
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Jqual
   LOGICAL, INTENT(INOUT) :: Lqual
   LOGICAL, INTENT(OUT) :: Lqread
   CHARACTER(*), INTENT(INOUT) :: Cunits
   CHARACTER(*), INTENT(INOUT) :: Ctype
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iuhead
   INTEGER, INTENT(INOUT) :: Kuhead
   INTEGER, INTENT(OUT) :: Nuhead
   INTEGER(KIND=INT32), INTENT(OUT) :: Iofset
   INTEGER, INTENT(OUT) :: Jcomp
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(12) :: cdate1, cdate2
   CHARACTER(8) :: cscrat
   CHARACTER(4) :: ctime1, ctime2
   CHARACTER(80) :: ctspat
   INTEGER :: i, iblock, iday, ierr, ietime, ifunit, imon, istime, iyr, j, jday, jmon, jstat, jyr, &
         n, nadata, ndate1, ndate2, nday, nhead, nldata, npath, nstart, ntspat, numdat
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER, EXTERNAL :: idaywk, ihm2m, inctim, m2ihm, nindx, nopers
   INTEGER(KIND=INT32) :: intl, ioff, jul, julast, jule, juls, julsd
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   LOGICAL :: lfound, lpath, lqblok, ltimew
   EXTERNAL chrlnb, datjul, holchr, juldat, ymddat, zbdump, zbegdt, zerror, zgintl, zgtrec, &
         zincbk, zofset, zrdinf, zrrtsb, zupath
   !
   ! End of declarations
   !

   !     Z-Retrieve Regular interval Time-Series data
   !     This routine provides an altertantive means from ZGTDTS of
   !     retrieving time-series data.  Data can either be retrieved
   !     according to a time window set, or all the data from the
   !     pathname specified.

   !     Input:
   !        IFLTAB:  Working DSS array used in ZOPEN call.  Must be
   !                 be dimensioned as INTEGER with 1200 words
   !        CPATH:   Pathname of the data to be retrieved.  If a time
   !                 window is specified (CDATE and CTIME), the 'D'
   !                 part is ignored;  Otherwise all parts must be
   !                 correct.  CPATH sould be declared as CHARACTER*80
   !        CDATE:   Beginning date of the time window.  This may be
   !                 a standard military style date (e.g. 01MAR74).
   !                 If the data is to be retrieved without a time window
   !                 (i.e. all data specified by pathname), set CDATE to
   !                 all blanks, or make length short (e.g. ' ').
   !        CTIME:   Beginning time of the time window.  This must be
   !                 a standard 24 hour clock time (e.g. 1630).  If no
   !                 time window is set, this parameter is ignored.
   !                 CTIME should be declared as CHARACTER*4.
   !        NVALS:   The number of data values to retrieve.  This parameter
   !                 defines the end of the time window.  If the entire
   !                 record is to be retrived (CDATE equal ' '), then NVALS
   !                 is returned with the number of data read.  In this
   !                 case, VALUES must be dimensioned large enough to
   !                 hold all the data in the record, and NVALS may be
   !                 the dimension of the array VALUES.
   !     Output:
   !        NVALS:   The number of data retrieved.  Note that this is
   !                 also and input argument.
   !        VALUES:  The data retrieved.
   !        CUNITS:  Character string returning the units of the data.
   !                 CUNITS must be declared CHARACTER*8
   !        CTYPE:   Character string returning the type of the data
   !                 (e.g., PER-AVER).  CTYPE must be declared CHARACTER*8
   !        IOFSET:  The time offset of the data in minutes.  If there
   !                 is no offset, IOFSET is returned as zero.
   !        ISTAT:   Integer status parameter, indicating the
   !                 successfullness of the retrieval.
   !                 ISTAT = 0  All ok.
   !                 ISTAT = 1  Some missing data (still ok)
   !                 ISTAT = 2  Missing data blocks, but some data found
   !                 ISTAT = 3  Combination of 1 and 2 (some data found)
   !                 ISTAT = 4  No data found, although a pathname was read
   !                 ISTAT = 5  No pathname(s) found
   !                 ISTAT > 9  Illegal call to ZRRTS

   !     Written by Bill Charley

   !     DIMENSION STATEMENTS

   !     Argument Dimensions

   !     INTEGER*6 IFLTAB(*), IUHEAD(*), JQUAL(*)
   !     INTEGER IFLTAB(*), IUHEAD(*), JQUAL(*)

   !     Local Dimensions

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSTS

   nstart = 1
   Istat = 0
   Jcomp = 0
   Nuhead = 0
   lpath = .FALSE.
   Lqread = .FALSE.

   ifunit = Ifltab(KUnit)

   !     IF (IFLTAB(1).EQ.4) THEN
   !     CALL ZRRTS ( IFLTAB, CPATH, CDATE, CTIME, NVALS, VALUES,
   !    * CUNITS, CTYPE, IOFSET, ISTAT)
   !     NUHEAD = 0
   !     JCOMP = 0
   !     LQREAD = .FALSE.
   !     RETURN
   !     ENDIF

   !     If a debug level is on, print out information
   IF (MLevel >= 7) THEN
      WRITE(MUnit, 99001) ifunit
      99001 FORMAT(t10, "----- Entering ZRRTSX for unit", i3, " -----")
   END IF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZRRTSX", 0, Ifltab, " ", 0, " ", 0)

   !     Unform the pathname
   CALL chrlnb(Cpath, npath)
   IF ((npath <= 80) .AND. (npath > 1)) THEN
      CALL zupath(Cpath, ibpart, iepart, ilpart, ierr)
      IF (ierr == 0) THEN
         IF (ilpart(5) < 4) THEN

            IF (MLevel >= 1) WRITE(MUnit, 99002) Cpath
            99002 FORMAT(/, " *****DSS*** ZRRTS:  FATAL ERROR  - NO TIME", " INTERVAL", /, &
                  " Pathname: ", a, /)
            Istat = 12
            GOTO 200
         ELSE

            IF (MLevel >= 7) WRITE(MUnit, 99003) Cpath
            99003 FORMAT(" Pathname: ", a)

            !     Determine the time, interval in minutes
            i = 1
            CALL zgintl(intl, Cpath(ibpart(5):iepart(5)), numdat, i)
            IF (i < 0) THEN

               IF (MLevel >= 1) WRITE(MUnit, 99004) Cpath(ibpart(5):iepart(5)), intl, Cpath
               99004 FORMAT(/, " *****DSS*** ZRRTS:  FATAL ERROR  - NON-STANDARD TIME", &
                     " INTERVAL" &
                     , /, &
                     " Interval: ", a, 2X, i8, /, " Pathname: ", a, /)
               Istat = 12
               GOTO 200
            ELSE

               !     See if a time window has been set
               ltimew = .FALSE.
               i = len(Cdate)
               IF (i > 4) THEN
                  j = nindx(Cdate, " ")
                  IF (j/=0) ltimew = .TRUE.
               END IF

               !     Check that a positive number of data was requested
               IF (Nvals <= 0) THEN

                  IF (MLevel >= 1) WRITE(MUnit, 99005) Nvals, Cpath
                  99005 FORMAT(/, " *****DSS*** ZRRTS:  FATAL ERROR  - NUMBER OF VALUES", &
                        " REQUESTED LESS THAN 1", /, " NVALS: ", i8, /, " Pathname: ", a, /)
                  Istat = 11
                  GOTO 200
               ELSE

                  IF (.NOT.ltimew) THEN
                     IF (MLevel >= 7) WRITE(MUnit, 99006) intl, Nvals
                     99006 FORMAT(t10, "No time Window set.  Interval:", i7, "  Maximum", &
                           " number of data values:", i7, /, t10, "Computed Maximum Times:")
                     IF (Nvals < numdat) THEN
                        IF (MLevel >= 5) WRITE(MUnit, 99007) Cpath(1:npath), Nvals, numdat
                        99007 FORMAT(" -----DSS--- ZRRTS:  Warning - More data available", &
                              " than requested", /, " Pathname: ", a, /, " Number requested:", &
                              i5, "  Number Available:", i5)
                     END IF

                     !     If no time window set, compute the starting date and time
                     IF (ilpart(4) < 5) GOTO 100
                     CALL datjul(Cpath(ibpart(4):iepart(4)), juls, ierr)
                     IF (ierr/=0) GOTO 100
                     istime = 0
                     i = inctim(intl, 0, 1, juls, istime, juls, istime)
                     Nvals = min0(Nvals, numdat)

                  ELSE

                     !     Time window set - compute julian dates and times
                     CALL datjul(Cdate, juls, ierr)
                     IF (ierr/=0) THEN

                        IF (MLevel >= 1) WRITE(MUnit, 99008) Cdate, juls, Cpath
                        99008 FORMAT(/, " *****DSS*** ZRRTS:  FATAL ERROR  - ILLEGAL STARTING", &
                              " DATE SPECIFIED", /, " Date: ", a, 3X, i8, /, " Pathname: ", a, &
                              /)
                        Istat = 15
                        GOTO 200
                     ELSE
                        istime = ihm2m(Ctime)
                        IF (istime == 0) THEN
                           juls = juls - 1
                           istime = 1440
                        END IF
                        !     Check for an illegal starting time
                        IF ((istime < 0) .OR. (istime > 1440)) THEN

                           IF (MLevel >= 1) WRITE(MUnit, 99009) Ctime, istime, Cpath
                           99009 FORMAT(/, &
                                 " *****DSS*** ZRRTS:  FATAL ERROR  - ILLEGAL STARTING", &
                                 " TIME SPECIFIED", /, " Time: ", a, 3X, i8, /, " Pathname: ", &
                                 a, /)
                           Istat = 15
                           GOTO 200
                        ELSE
                           !     If the time is not on the standard boundaries, adjust it
                           CALL zofset(juls, istime, intl, 1, ioff)
                        END IF
                     END IF

                  END IF

                  !     Compute the ending time from the number of values desired
                  i = inctim(intl, 0, Nvals - 1, juls, istime, jule, ietime)

                  IF (MLevel >= 7) THEN
                     IF (ltimew) WRITE(MUnit, 99010) intl, Nvals
                     99010 FORMAT(t10, "Time Window set.  Interval:", i6, "  Number of", &
                           " data values:", i7)
                     CALL juldat(juls, 1, cdate1, ndate1)
                     CALL juldat(jule, 1, cdate2, ndate2)
                     i = m2ihm(istime, ctime1)
                     i = m2ihm(ietime, ctime2)
                     WRITE(MUnit, 99011) cdate1(1:ndate1), ctime1, juls, istime, cdate2(1:ndate2) &
                           , ctime2, jule, ietime, ioff
                     99011 FORMAT(t10, "Starting date and time:  ", a, 2X, a, "  (", i7, i5, &
                           ")", / &
                           , &
                           t10, "Ending   date and time:  ", a, 2X, a, "  (", i7, i5, ")", /, &
                           t10, "Input time offset:", i7)
                  END IF

                  !     Obtain the date of the first block
                  CALL zbegdt(juls, intl, iyr, imon, iday, iblock)
                  julsd = iymdjl(iyr, imon, iday)

                  !     Get the date of the last block
                  CALL zbegdt(jule, intl, jyr, jmon, jday, iblock)
                  julast = iymdjl(jyr, jmon, jday)

                  !     Loop, reading data blocks, changing the D (date)
                  !     part of the pathname each time

                  cdate1 = " "
                  DO
                     !     Get the new D (Date) part
                     CALL ymddat(iyr, imon, iday, 104, cdate1, ndate1, ierr)
                     IF (ierr/=0) THEN

                        IF (MLevel >= 1) WRITE(MUnit, 99012) cdate1, iyr, imon, iday, Cpath
                        99012 FORMAT(/, &
                              " *****DSS*** ZRRTS:  FATAL ERROR  - UNABLE TO GENERATE", &
                              " BLOCK DATE", /, " Date: ", a, 3X, 3I8, /, " Pathname: ", a, /)
                        Istat = 15
                        GOTO 200
                     ELSE
                        julsd = iymdjl(iyr, imon, iday)

                        n = iepart(3) + 1
                        IF (ilpart(3) == 0) n = iepart(3)
                        ctspat = Cpath(1:n) // cdate1(1:ndate1) // Cpath(ibpart(5) - 1:npath)
                        CALL chrlnb(ctspat, ntspat)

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

                        !     Determine if this record exists.
                        !     If it does, read its information block.

                        CALL zrdinf(Ifltab, ctspat(1:ntspat), nhead, nadata, jstat)
                        IF (jstat/=0) THEN
                           lfound = .FALSE.
                        ELSE IF (Ifltab(KDtype)/=100) THEN

                           IF (MLevel >= 1) WRITE(MUnit, 99013) Cpath, Ifltab(KDtype)
                           99013 FORMAT(/, &
                                 " *****DSS*** ZRRTS:  FATAL ERROR  - The Data is not", &
                                 " Regular-Interval Time Series", /, " Pathname: ", a, /, &
                                 " Data Type:", i5, /)
                           Istat = 20
                           GOTO 200
                        ELSE
                           lfound = .TRUE.
                        END IF

                        IF (MLevel >= 8) THEN
                           WRITE(MUnit, 99014) lfound, ctspat
                           99014 FORMAT(t10, "After ZRDINF, Record found:", l2, /, t10, &
                                 "Pathname: ", &
                                 a)
                           IF (lfound) THEN
                              WRITE(MUnit, 99015) nadata, nhead, INfo(NPpwrd + KIcomp), &
                                    INfo(NPpwrd + KIqual)
                              99015 FORMAT(t10, "Number of actual data:", i5, &
                                    "  Header length:", &
                                    i4, &
                                    /, t10, "Compression:", i4, "  Quality:", i4)
                           END IF
                        END IF

                        IF (lfound) THEN

                           !     Write the message that the data was read
                           IF (MLevel >= 4) THEN
                              IF (L80col) THEN
                                 WRITE(MUnit, 99016) ctspat(1:ntspat)
                                 99016 FORMAT(" --ZREAD:  ", a)
                              ELSE
                                 WRITE(MUnit, 99017) Ifltab(KUnit), INfo(NPpwrd + KIver), &
                                       ctspat(1:ntspat)
                                 99017 FORMAT(" -----DSS--- ZREAD Unit", i4, "; Vers.", i5, ":", 2X&
                                       , a)
                              END IF
                           END IF

                           !     Determine the number of logical data values (which is different
                           !     when data compression or quality flags are used)
                           nldata = INfo(NPpwrd + KIlnda)

                           !     Determine if the data quality flag is set
                           IF (INfo(NPpwrd + KIqual) == 0) THEN
                              lqblok = .FALSE.
                           ELSE
                              lqblok = .TRUE.
                           END IF

                           !     Read the internal header (containing offset, units, etc.)
                           n = INfo(NPpwrd + KInihe)
                           IF (n > 0) CALL zgtrec(Ifltab, INtbuf, n, INfo(NPpwrd + KIaihe), .TRUE.)

                           !     If there is a user header, retrieve that
                           Nuhead = INfo(NPpwrd + KInuhe)
                           Nuhead = min0(Nuhead, Kuhead)
                           IF (Nuhead > 0) CALL zgtrec(Ifltab, Iuhead, Nuhead, INfo(NPpwrd + KIauhe&
                                 ) &
                                 , .TRUE.)

                        ELSE

                           !     Record not found - need to compute the number of data that would
                           !     have been read
                           nldata = nopers(intl, 0, julsd, 0, jul, 0)

                        END IF

                        !     If there is no time window, set the number of data
                        IF (.NOT.ltimew) THEN
                           nldata = min0(nldata, Nvals)
                           Nvals = nldata
                        END IF

                        !     Now retrieve the data

                        CALL zrrtsb(Ifltab, juls, istime, intl, julsd, nstart, nldata, nadata, &
                              Nvals, Values, Jqual, lqblok, Lqual, Jcomp, lfound, Istat)
                        IF (Istat > 9) THEN

                           IF (MLevel >= 1) WRITE(MUnit, 99018) Istat, Cpath
                           99018 FORMAT(/, " *****DSS*** ZRRTS:  FATAL ERROR  - UNABLE TO ", &
                                 " RETRIEVE DATA", /, " Status: ", i8, /, " Pathname: ", a, /)
                           GOTO 200
                        ELSE

                           !     Clear the Buffer save flags set above by calling ZBDUMP
                           CALL zbdump(Ifltab, 1)

                           !     If this record was not found, write an error message

                           IF (.NOT.lfound) THEN

                              IF ((Istat == 0) .AND. (MLevel >= 2)) WRITE(MUnit, 99019) ifunit, &
                                    ctspat
                              99019 FORMAT(" -----DSS*** ZRRTS:  CAUTION - Data block not ", &
                                    "found in file.  Unit:", i4, /, " Pathname: ", a)

                              IF (.NOT.ltimew) THEN
                                 Istat = 5
                                 GOTO 2
                              ELSE
                                 Istat = 2
                              END IF

                           ELSE
                              !     Get the data time offset, data type, and data units
                              Iofset = INtbuf(1)
                              CALL holchr(INtbuf(2), 1, 8, cscrat, 1)
                              Cunits = cscrat
                              CALL holchr(INtbuf(4), 1, 8, cscrat, 1)
                              Ctype = cscrat
                              lpath = .TRUE.
                           END IF

                           IF ((lqblok) .AND. (Lqual)) Lqread = .TRUE.

                           !     If not time window set, set the status flag and return.
                           IF (ltimew) THEN
                              !     Are we done reading the data?
                              IF (nstart <= Nvals) THEN
                                 !     Need to read more data, loop back to 100
                                 IF (jul <= julast) CYCLE
                              END IF
                           END IF

                           !     Reading complete.  Locate any missing data and indicate in ISTAT
                           IF (Istat < 4) THEN
                              lfound = .FALSE.
                              DO i = 1, Nvals
                                 IF (Values(i) == -901.0) THEN
                                    IF (Istat < 1) THEN
                                       Istat = 1
                                    ELSE IF (Istat > 1) THEN
                                       Istat = 3
                                    END IF
                                 ELSE IF (Values(i)/=-902.0) THEN
                                    lfound = .TRUE.
                                 END IF
                              END DO
                              !     All missing data, but pathname(s) read?
                              IF (.NOT.lfound) Istat = 4
                              !     No Pathnames found?
                              IF (.NOT.lpath) Istat = 5
                           END IF
                        END IF

                        2 IF (Istat >= 5) THEN
                           Cunits = " "
                           Ctype = " "
                        END IF
                        IF (MLevel >= 7) WRITE(MUnit, 99020) Nvals, Istat, Iofset, Cunits, Ctype
                        99020 FORMAT(t8, "----- Exiting ZRRTS, Number of data values:", i7, &
                              ",  Status:", i3/, t10, "Offset:", i8, ",  Units: ", a, &
                              ",  Type:", a)

                        RETURN
                     END IF
                  END DO
               END IF
            END IF
         END IF
      END IF
   END IF

   !     --- ERROR STATEMENTS ---

   100 IF (MLevel >= 1) WRITE(MUnit, 99021) npath, Cpath
   99021 FORMAT(/, " *****DSS*** ZRRTS:  FATAL ERROR  - ILLEGAL PATHNAME", " OR PATHAME LENGTH", /,&
         " Length: ", i5, /, " Pathname: ", a, /)
   Istat = 24

   200 Nvals = 0
   IF (MLevel >= 7) WRITE(MUnit, 99022) Istat
   99022 FORMAT(t10, "----- Exiting ZRRTS, Error return; Status:", i4)

END SUBROUTINE zrrtsx
