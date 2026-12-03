SUBROUTINE zcorec(Iftold, Iftnew, Cpold, Cpnew, Ibuff1, Kbuff1, Ibuff2, Kbuff2, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         kreado, &
         kiqual, &
         kbainf, &
         kicomp, &
         kipass, &
         kiadat, &
         kilnda, &
         kitype, &
         kiver, &
         kiprog, &
         kidate, &
         kitime, &
         kitag, &
         kiaihe, &
         kiache, &
         kiauhe, &
         kiprec, &
         kcompn
   USE hec_zdsscz_state, ONLY: ctime, &
         cdate, &
         cprog, &
         ctag
   USE hec_zdssnz_state, ONLY: nprogc, &
         ntagc, &
         ndatec, &
         ntimec, &
         ninfo, &
         nldata, &
         npass
   USE hec_zdsslz_state, ONLY: ltscmp, &
         lwrite, &
         lprotc
   USE hec_zdssiz_state, ONLY: ipnbin, &
         info, &
         ipass, &
         jpnbin, &
         nppwrd, &
         ibver, &
         itype, &
         iprec
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iftold
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iftnew
   CHARACTER(*) :: Cpold
   CHARACTER(*) :: Cpnew
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ibuff1
   INTEGER, INTENT(IN) :: Kbuff1
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ibuff2
   INTEGER, INTENT(INOUT) :: Kbuff2
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   REAL :: b
   CHARACTER(9) :: cdat, csdate
   CHARACTER(8) :: csprog, ctype, cunits
   CHARACTER(4) :: cstime, ctim
   INTEGER :: i, idata, ierr, isize, isprec, isver, itime, iuhead, j, jdata, jhead, jstat, n, &
         nchead, nd, ndata, ndtot, nh, nhtot, nihead, nlen, npnew, nuhead, nvals
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER(KIND=INT32) :: idadd, idum, ihadd, intl, iofset, jdadd, jhadd, jul
   INTEGER(KIND=INT32), DIMENSION(20) :: inforn
   LOGICAL :: l, lfound, lretag
   INTEGER, EXTERNAL :: m2ihm
   EXTERNAL chrlnb, datjul, holchr, juldat, zcheck, zgintl, zgtrec, zmultu, znwrit, zofset, &
         zowrit, zptrec, zreadx, zrrtsx, zsrtsx, zupath
   !
   ! End of declarations
   !

   !     Copy a single record using buffered reads and writes.
   !     This allows us to copy as big as record as in the file
   !     (unlimited size).
   !     The record can be copied from another file, or can be duplicated
   !     in the same file (with a different pathname)

   !     Written by Bill Charley, HEC, 1989.

   !     INTEGER*6 IFTOLD(*), IFTNEW(*), IBUFF1(*), IBUFF2(*), INFORN(20)

   !     INTEGER IFTOLD(*), IFTNEW(*), IBUFF1(*), IBUFF2(*), INFORN(20)
   !     INTEGER*6 IDADD, JDADD, IHADD, JHADD, IDUM

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Iftold(KUnit), Cpold, Iftnew(KUnit), Cpnew, Kbuff1, &
         Kbuff2
   99001 FORMAT(t6, "-----DSS---Debug: Enter ZCOREC", /, t5, "From:  Unit:", i4, "  Path: ", a, /, &
         t5, "  To:  Unit:", i4, "  Path: ", a, /, t5, "KBUFF1:", i8, ",  KBUFF2:", i8)

   !     Is ISTAT -5 to indicate that we are retagging?
   IF (Istat == -5) THEN
      lretag = .TRUE.
   ELSE
      lretag = .FALSE.
   END IF

   Istat = 0
   IF ((Kbuff1 <= 0) .OR. (Kbuff2 <= 0)) THEN

      Istat = -1
      IF (MLevel >= 1) WRITE(MUnit, 99002) Kbuff1, Kbuff2
      99002 FORMAT(/, " -----DSS---ZCOREC:  ERROR;  Null length buffer(s)", &
            " supplied for copy", / &
            , &
            " Buffer Sizes:", 2I8, /)
   ELSE

      !     Are we in a read only state?
      IF (Iftnew(KReado) == 1) GOTO 200

      !     Get multiple user access
      CALL zmultu(Iftnew, .TRUE.)

      CALL zreadx(Iftold, Cpold, Ibuff1, Kbuff1, nihead, Ibuff2, Kbuff2, nchead, iuhead, 0, &
            nuhead, idata, 0, ndata, 0, lfound)
      IF (.NOT.lfound) THEN
         Istat = 1
         GOTO 100
      END IF
      IF ((nihead > Kbuff1) .OR. (nchead > Kbuff2)) THEN

         Istat = -2
         IF (MLevel >= 2) WRITE(MUnit, 99003) nihead, Kbuff1, nchead, Kbuff2
         99003 FORMAT(/, " -----DSS---ZCOREC:  ERROR;  Insufficient buffer(s)", " supplied for" // &
               " copy", &
               /, " Needed:", i9, ",  Supplied:", i9, ";    Needed:", i9, ",  Supplied:", i9)
      ELSE

         !     Save pertainent info from the info block
         nlen = KIqual - KIlnda + 1
         DO i = 1, nlen
            j = i + NPpwrd + KIlnda - 1
            inforn(i) = INfo(j)
         END DO
         DO i = 1, NPass
            j = i + NPpwrd + KIpass - 1
            IPass(i) = INfo(j)
         END DO

         idadd = INfo(NPpwrd + KIadat)
         ihadd = INfo(NPpwrd + KIauhe)
         IType = INfo(NPpwrd + KItype)
         NLdata = INfo(NPpwrd + KIlnda)
         CTag = " "
         CALL holchr(INfo(NPpwrd + KItag), 1, NTagc, CTag, 1)
         IF (lretag) CTag = " "

         IF (MLevel >= 3) WRITE(MUnit, 99004) Cpnew
         99004 FORMAT(" -----DSS--- ZCOREC;  Record: ", a)

         !     If this data is time-series, and we need to use the compression
         !     method of the new file, call ZRRTSX, then ZSRTSX to do this
         IF ((IType == 100) .AND. (LTscmp) .AND. (INfo(NPpwrd + KIqual) == 0)) THEN
            IF ((Iftnew(KCompn) > 0) .OR. (INfo(NPpwrd + KIcomp) > 0)) THEN
               cdat = " "
               nvals = Kbuff1
               CALL zrrtsx(Iftold, Cpold, cdat, ctim, nvals, Ibuff1, idum, .FALSE., l, cunits, &
                     ctype, Ibuff2, Kbuff2, nuhead, iofset, j, jstat)
               IF (jstat >= 5) THEN

                  Istat = 1
                  IF (MLevel >= 2) WRITE(MUnit, 99005) Cpold, jstat
                  99005 FORMAT(/, " -----DSS---ZCOREC:  ERROR;  Unable to Retrieve Data", /, &
                        " Pathname: ", a, /, " Status:", i5)
               ELSE

                  !     Reset the record information to match the old record
                  isver = IBver
                  isprec = IPrec
                  csprog = CProg
                  csdate = CDate
                  cstime = CTime
                  IBver = INfo(NPpwrd + KIver)
                  IPrec = INfo(NPpwrd + KIprec)
                  CALL holchr(INfo(NPpwrd + KIprog), 1, NProgc, CProg, 1)
                  CALL holchr(INfo(NPpwrd + KIdate), 1, NDatec, CDate, 1)
                  CALL holchr(INfo(NPpwrd + KItime), 1, NTimec, CTime, 1)
                  IF (lretag) CTag = " "

                  !     Get the date and time of the data (and adjust the offset)
                  CALL zupath(Cpold, ibpart, iepart, ilpart, i)
                  cdat = Cpold(ibpart(4):iepart(4))
                  CALL datjul(cdat, jul, ierr)
                  i = 1
                  CALL zgintl(intl, Cpold(ibpart(5):iepart(5)), n, i)
                  itime = 1
                  CALL zofset(jul, itime, intl, 2, iofset)
                  CALL juldat(jul, 104, cdat, n)
                  n = m2ihm(itime, ctim)

                  CALL zsrtsx(Iftnew, Cpnew, cdat, ctim, nvals, Ibuff1, idum, .FALSE., cunits, &
                        ctype, Ibuff2, nuhead, 0, 0, b, l, l, n, jstat)

                  !     Reset the record information
                  IBver = isver
                  IPrec = isprec
                  CProg = csprog
                  CDate = csdate

                  CTime = cstime
               END IF
               GOTO 100
            END IF
         END IF

         !     Check if new record exists
         LWrite = .TRUE.
         CALL chrlnb(Cpnew, npnew)
         CALL zcheck(Iftnew, Cpnew, npnew, jhead, jdata, lfound)

         !     If the pathname was not found by ZCHECK write new pointers

         IF (.NOT.lfound) THEN

            CALL znwrit(Iftnew, Cpnew, npnew, nihead, nchead, nuhead, ndata)

         ELSE IF (LProtc) THEN

            Istat = 2
            IF (MLevel >= 2) WRITE(MUnit, 99006) Cpnew
            99006 FORMAT(" -----DSS---ZCOREC:  Write Protection for Existing", &
                  " Record (no data written)", /, " Pathname: ", a)
            GOTO 200
         ELSE
            CALL zowrit(Iftnew, Cpnew, npnew, nihead, nchead, nuhead, ndata)

         END IF

         !     Update the information block to contain what the old one had

         DO i = 1, nlen
            j = i + NPpwrd + KIlnda - 1
            INfo(j) = inforn(i)
         END DO
         DO i = 1, NPass
            j = i + NPpwrd + KIpass - 1
            INfo(j) = IPass(i)
         END DO

         isize = NPpwrd + NInfo
         CALL zptrec(Iftnew, INfo, isize, IPnbin(JPnbin + NPpwrd + KBainf), .FALSE.)

         !     Now store the internal header and the compression headers
         !     Store the header array
         IF (nihead > 0) CALL zptrec(Iftnew, Ibuff1, nihead, INfo(NPpwrd + KIaihe), .FALSE.)
         IF (nchead > 0) CALL zptrec(Iftnew, Ibuff2, nchead, INfo(NPpwrd + KIache), .FALSE.)

         !     Copy the Users Header block
         IF (nuhead > 0) THEN
            nh = min0(nuhead, Kbuff1)
            nhtot = 0
            jhadd = INfo(NPpwrd + KIauhe)
            Loop_1_1: DO
               CALL zgtrec(Iftold, Ibuff1, nh, ihadd, .FALSE.)
               CALL zptrec(Iftnew, Ibuff1, nh, jhadd, .FALSE.)
               nhtot = nhtot + nh
               IF (nhtot < nuhead) THEN
                  ihadd = ihadd + nh
                  jhadd = jhadd + nh
                  nh = nuhead - nhtot
                  nh = min0(nh, Kbuff1)
                  CYCLE
               END IF
               EXIT Loop_1_1
            END DO Loop_1_1
         END IF

         !     Copy the data array
         IF (ndata > 0) THEN
            nd = min0(ndata, Kbuff1)
            ndtot = 0
            jdadd = INfo(NPpwrd + KIadat)
            Loop_1_2: DO
               CALL zgtrec(Iftold, Ibuff1, nd, idadd, .FALSE.)
               CALL zptrec(Iftnew, Ibuff1, nd, jdadd, .FALSE.)
               ndtot = ndtot + nd
               IF (ndtot < ndata) THEN
                  idadd = idadd + nd
                  jdadd = jdadd + nd
                  nd = ndata - ndtot
                  nd = min0(nd, Kbuff1)
                  CYCLE
               END IF
               EXIT Loop_1_2
            END DO Loop_1_2
         END IF
      END IF
   END IF

   !     Release multiple user access
   100 CALL zmultu(Iftnew, .FALSE.)
   LWrite = .FALSE.
   IF (MLevel >= 11) WRITE(MUnit, 99007)
   99007 FORMAT(t6, "-----DSS---Debug: Exit ZCOREC")
   RETURN

   200 IF (MLevel >= 1) WRITE(MUnit, 99008) Cpnew
   99008 FORMAT(" -----DSS---ZCOREC:  ERROR;  File has Read Access Only", /, " Pathname: ", a)
   Istat = -12
   GOTO 100

END SUBROUTINE zcorec
