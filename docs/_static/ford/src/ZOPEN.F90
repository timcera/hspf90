SUBROUTINE zopen(Ifltab, Cfname, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdss_state, ONLY: LFirst
   USE hec_zdsskz_state, ONLY: &
         knv, &
         kunit, &
         kmult, &
         kperm, &
         kdss, &
         knrecs, &
         kfsize, &
         klock, &
         kdead, &
         kvers, &
         kcreat, &
         klwdat, &
         klwtim, &
         kreado, &
         khash, &
         ktable, &
         kbnblk, &
         kbnrem, &
         kbnsiz, &
         kafbin, &
         kseqno, &
         kanbin, &
         kfilew, &
         kmxrec, &
         kbsadd, &
         key1, &
         key2, &
         key3, &
         kbins, &
         khused, &
         kbover, &
         kmaxph, &
         kcompi, &
         kcompn, &
         kcomp, &
         khandl, &
         kfiles, &
         kitsin, &
         kitsda, &
         kitsmo, &
         kitsye, &
         kitsde, &
         kitsce, &
         kwlock, &
         kexcl
   USE hec_zdsslz_state, ONLY: ldunit, &
         lexcl, &
         lwlock, &
         lfdate, &
         lszset, &
         lstabl, &
         lreado
   USE hec_zdsscz_state, ONLY: cdss, &
         ctime, &
         cdate, &
         cvers, &
         csize, &
         cfdate
   USE hec_zdssnz_state, ONLY: nrecl, &
         ndssc, &
         nversc, &
         ndatec, &
         ntimec, &
         nkey, &
         nperm, &
         nfiles, &
         nunit, &
         idunit, &
         nsize
   USE hec_zdssiz_state, ONLY: info, &
         izero, &
         ihsize
   USE hec_zdssbz_state, ONLY: mxbuff, &
         jcrec, &
         jbuff, &
         lsbuff, &
         lockbf
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(64), INTENT(INOUT) :: Cfname
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: cname
   CHARACTER(20) :: ctemp
   INTEGER :: i, ierr, ilen, iunit, iwrd, j, jsize, k, n
   INTEGER(KIND=INT32) :: ifsize, irec, isize, jrec, nadd
   INTEGER, SAVE :: ihandl
   LOGICAL :: lexist, lnew, lop
   EXTERNAL chrhol, chrlnb, getnam, holchr, when, zabort, zbdump, zfname, zfsize, zgetad, zgetrw, &
         zgtrec, zinit, zlahey, zptrec
   !
   ! End of declarations
   !

   !     SUBROUTINE ZOPEN6 ( IFLTAB, CFNAME, ISTAT)

   !     Open DSS file called CFNAME
   !     The file will be generated if not existing
   !     Initalizes DSS software, and sets up DSS file
   !     structure in CFNAME

   !     DSS File Structure Level 6:  Written by Bill Charley and
   !                                  Art Pabst, HEC 1988

   !     INTEGER*6 IFLTAB(*), NADD, IFSIZE, ISIZE

   !     INTEGER IFLTAB(*)

   !     CHARACTER CPRGN*17   !!!TEMP FOR HARRIS tracking

   !     SAVE LFIRST

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSMZ

   DATA ihandl/0/

   IF (MLevel >= 10) WRITE(MUnit, 99001) Cfname
   99001 FORMAT(/, t3, "-----DSS---Debug:  Enter ZOPEN", /, t8, "File Name Provided: ", a)

   !     If this is the first access to a DSS subroutine, initialize
   IF (LFirst) CALL zinit
   LFirst = .FALSE.

   !     Add any file name extension and determine if the file exists.
   CALL zfname(Cfname, cname, ilen, lexist)

   IF (ilen == 0) THEN
      WRITE(MUnit, 99002)
      99002 FORMAT(/, t3, "-----DSS*** ZOPEN ERROR:  No File Name Specified!"/)
      Istat = -10
      !     CALL CLOSF (IHANDL, ISTAT)
      !     CALL GIOPSW (IUNIT, '14, ISTAT)
      IF (MLevel >= 10) WRITE(MUnit, 99016) Istat
      RETURN
   END IF

   Istat = 0
   Ifltab(KReado) = 0
   lnew = .NOT.lexist

   IF (MLevel >= 10) WRITE(MUnit, 99003) lexist, cname(1:ilen)
   99003 FORMAT(/, t3, "-----DSS---Debug:  ZOPEN;  Exist: ", l1, ";  File: ", a)

   CALL when(CDate, CTime)
   Loop_1_1: DO

      !     Check if the unit is defined by a ZSET call
      IF (LDunit) THEN
         iunit = IDunit
         LDunit = .FALSE.
      ELSE
         NUnit = NUnit + 1
         IF (NUnit > 200) NUnit = 200
         iunit = NUnit
      END IF

      !     See if this unit number is already being used
      !     (where FORTRAN I/O is used only).
      INQUIRE(UNIT = iunit, OPENED=lop)
      IF (lop) THEN
         IF (iunit < 200) CYCLE
      END IF
      EXIT Loop_1_1
   END DO Loop_1_1

   IF ((iunit <= 0) .OR. (iunit > 200)) THEN
      WRITE(MUnit, 99004) iunit
      99004 FORMAT(//, " ***** ILLEGAL UNIT NUMBER FOR DSS FILE:", i9)
      CALL zabort(Ifltab, 20, "ZOPEN ", iunit, Ifltab(1), "Illegal Unit")
   END IF

   !     On the Harris, make a shared file assignment

   !     CALL ZASSIG ( IUNIT, CNAME(1:ILEN), IMULT, LNEW)

   !     IF (IMULT.LT.0) THEN
   !     IF (MLEVEL.GE.1) WRITE ( MUNIT, 80) CNAME
   !80   FORMAT (' -----DSS*** ZOPEN:  Error - Unable to Open File: ',A/)
   !     ISTAT = -1
   !     GO TO 800
   !     ENDIF

   !     Set this file type for multiple user access
   !     IF IFLTAB(KMULT) = 1, MULTIPLE USER ACCESS
   !     IF IFLTAB(KMULT) = 2, NO MULTIPLE USER ACCESS

   IF (LExcl) THEN
      Ifltab(KMult) = 2
      Ifltab(KExcl) = 1
   ELSE
      Ifltab(KMult) = 1
      Ifltab(KExcl) = 0
   END IF
   Ifltab(KMult) = 2

   !     For Lahey, be sure the file ends in an even record length!
   IF (lexist) CALL zlahey(cname, iunit)

   !     Open the file
   !     CALL GIOPSW (IUNIT, '13, JSTAT)
   OPEN(UNIT = iunit, ACCESS="DIRECT", RECL=NRecl, FILE=cname, IOSTAT=Istat)

   !     If new create it
   !     IMODE = 66
   !     IF (LNEW) THEN
   !     CALL CREAF (CNAME(1:ILEN)//CHAR(0), 0, IHANDL, ISTAT)
   !     CALL CLOSF (IHANDL, ISTAT)
   !     ELSE
   !     See if the file is in a read only mode or not
   !     CALL FILEN (CNAME(1:ILEN)//CHAR(0), 0, 'F', CTEMP, IFSIZE,
   !    * CTEMP, CTEMP, IATT, ISTAT)
   !     IF (LBTEST(IATT,0)) THEN
   !     IMODE = 64
   !     IFLTAB(KREADO) = 1
   !     ENDIF
   !     ENDIF

   !     Open in DOS with Deny None and read/write for Network
   !     CALL OPENF ( CNAME(1:ILEN)//CHAR(0), IMODE, IHANDL, ISTAT)

   !     Check that the file can be locked (locus=2)
   !     CALL EXTERR (IEX, ICL, IAC, ILOCUS)
   !     IF (ILOCUS.EQ.2) IFLTAB(KMULT) = 1
   !     IF (MLEVEL.GE.10) WRITE (MUNIT,101) ILOCUS, IFLTAB(KMULT)
   !101  FORMAT (T7,'Locus:',I5,',  Multiple user access:',I4)

   !     CNAME(ILEN+1:ILEN+1) = CHAR(0)
   !     CALL OPENF ( CNAME(1:ILEN+1), 10, IHANDL, ISTAT)
   !     IF (ISTAT.NE.0) THEN
   !     CALL OPENF ( CNAME(1:ILEN+1), 0, IHANDL, ISTAT)
   !     IF (ISTAT.EQ.0) IFLTAB(KREADO) = 1
   !     ENDIF
   !     CNAME(ILEN+1:ILEN+1) = ' '

   IF (MLevel >= 11) WRITE(MUnit, 99005) Istat, iunit, lnew, NRecl, Ifltab(KMult), Ifltab(KExcl), &
         cname(1:ilen)
   99005 FORMAT(t7, "Open status:", i5, ",  Unit:", i4, ",  New:", l2, ",  Record Length:", i5, &
         " Bytes", /, t7, "Multiple User Access:", i4, ",  Exclusive Access:", i4, /, t7, &
         "Name: ", a)

   IF (MLevel >= 11) WRITE(MUnit, *) " Handle: ", ihandl

   IF (Istat/=0) THEN
      !     On the Harris, test bit 17 to see if we opened ok
      !     IF (LBTEST(JSTAT,17)) THEN
      !     If an error occured during giop open, try re-opening with
      !     a FROTRAN open.  This should give the user an understandable
      !     I/O status.
      !     OPEN (UNIT=IUNIT,ACCESS='DIRECT',RECL=NRECL,IOSTAT=ISTAT)
      IF (Istat/=0) THEN
         WRITE(MUnit, 99006) cname, Istat
         99006 FORMAT(/, " -----DSS*** ZOPEN:  Error - Unable to Open File: ", a, /"    Open" // &
               " Status:", &
               i8, /)
         GOTO 100
      END IF
   END IF

   CALL getnam(iunit, cname, ierr)
   CALL chrlnb(cname, ilen)

   !     Determine if we have write access to the file
   IF (LReado) Ifltab(KReado) = 1
   !     CALL LFINFO (IUNIT, IFCB, IFLAGS, IASTAT, IST)
   !     IF (.NOT.LBTEST(IASTAT,0)) IFLTAB(KREADO) = 1

   !     Save File structure verion in file table
   Ifltab(KNv) = 6
   Ifltab(KUnit) = iunit
   !     IFLTAB(KHANDL) = IHANDL
   Ifltab(KHandl) = iunit
   NFiles = NFiles + 1
   Ifltab(KFiles) = NFiles
   !     CALL CH2HOL (CNAME, IFLTAB(KNAME), 16)
   !     CALL CH2HOL (CNAME, IFLTAB(KNAME), 8)
   Ifltab(KFilew) = 1

   !     Set KEY elements in IFLTAB (to insure that it
   !     does not become corrupt)

   Ifltab(KEy1) = NKey
   Ifltab(KEy2) = NKey
   Ifltab(KEy3) = NKey

   !     Initialize buffer parameters

   Ifltab(KLock) = 0
   Ifltab(KWlock) = 0
   CALL zbdump(Ifltab, 1)

   !     Get permanent section of file (if it exists)

   IF (.NOT.lnew) THEN
      nadd = 1
      CALL zgtrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .FALSE.)

      !     Was this file not closed with write lock on last time?
      IF (Ifltab(KFsize) == -1357) THEN
         IF (MLevel >= 1) WRITE(MUnit, 99007) cname(1:ilen)
         99007 FORMAT(/, " *****DSS***ZOPEN:  File was not closed during a", " Locked Access", /, &
               " The file size is unknown;  Name: ", a, /, " --- FILE ACCESS IS READ ONLY ---", &
               /, " Squeeze the file with DSSUTL to correct this condition.")
         !     Set in a read only state (so we can at least squeeze the file)
         Ifltab(KReado) = 1
         !     Get the best estimate of the file size.
         !  !!!!!!!!FIX ME !!!!!!!!!!
         ifsize = 0
         !     CALL FILEN (CNAME(1:ILEN)//CHAR(0), 0, 'F', CTEMP, IFSIZE,
         !    * CTEMP, CTEMP, IDUM, ISTAT)
         !     IFSIZE = ((IFSIZE - 1)/ 4) + 1
         !     CALL GIOPLW ( IUNIT, '23, I, '37777777, IS)
         !     CALL GETE (I)
         !     IFSIZE = I
         !     IFSIZE = IFSIZE * 56
         ifsize = ifsize + 1
         IF (ifsize < 100) ifsize = 9999999
         Ifltab(KFsize) = ifsize
      END IF

      !     If file has zero size, last open not complete (or not DSS file)
      IF (Ifltab(KFsize) <= 0) lnew = .TRUE.
   END IF

   !     Check if this is a DSS file
   CALL holchr(Ifltab(KDss), 1, NDssc, ctemp, 1)
   IF (MLevel >= 11) WRITE(MUnit, 99008) ctemp(1:NDssc), CDss(1:NDssc)
   99008 FORMAT(t11, "File Identifier Read -", a, "-  Current identifier -", a, "-")
   IF (lnew) ctemp = " "
   IF (ctemp(1:NDssc) == CDss(1:NDssc)) THEN
      !     Yes it is a DSS file -
      !     see if it is the current software version
      CALL holchr(Ifltab(KVers), 1, NVersc, ctemp, 1)
      IF (MLevel >= 11) WRITE(MUnit, 99009) ctemp(1:NVersc), CVers(1:NVersc)
      99009 FORMAT(t11, "File Version Read -", a, "-  Current Version -", a, "-")

      IF (ctemp(1:2) == CVers(1:2)) THEN
         !     Yes it is
         IF (MLevel >= 1) WRITE(MUnit, 99010) cname(1:ilen), iunit, ctemp(1:NVersc)
         99010 FORMAT(t5, "-----DSS---ZOPEN:  Existing File Opened,  File: ", a, /, t24, &
               "Unit:", &
               i4, &
               ";  DSS Version: ", a)
         IF ((Ifltab(KReado) == 1) .AND. (MLevel >= 2)) WRITE(MUnit, 99011)
         99011 FORMAT(t24, "(Read Access Only)")
         IF ((MLevel >= 2) .AND. ((LStabl) .OR. (LSzset))) WRITE(MUnit, 99012)
         99012 FORMAT(t5, "-----DSS--- Parameters Set for Existing File Ignored")

         nadd = Ifltab(KFsize) - 1
         CALL zgetrw(nadd, irec, iwrd)
         Ifltab(KMxrec) = irec

      ELSE
         WRITE(MUnit, 99013) ctemp(1:NVersc), CVers(1:NVersc)
         Istat = -3

         !     Error occured - Close the file
         CLOSE(UNIT = iunit)
         IF (MLevel >= 10) WRITE(MUnit, 99016) Istat
         RETURN
      END IF

   ELSE

      !     Check for older software (incompatiable) versions
      IF (.NOT.lnew) THEN
         CALL holchr(Ifltab(KVers), 1, NVersc, ctemp, 1)
         IF (ctemp(2:2) == "-") THEN
            WRITE(MUnit, 99013) ctemp(1:NVersc), CVers(1:NVersc)
            Istat = -3
            CLOSE(UNIT = iunit)
            IF (MLevel >= 10) WRITE(MUnit, 99016) Istat
            RETURN
         END IF
      END IF

      !     New file - Be sure we are not read only
      IF (LReado) THEN
         WRITE(MUnit, 99014) cname(1:ilen)
         99014 FORMAT(/, " ----DSS---ZOPEN;  ERROR:  Read Access Only Given", " for New File", /, &
               " Unable to open file, Name: ", a)
         Istat = -2
         CLOSE(UNIT = iunit)
         IF (MLevel >= 10) WRITE(MUnit, 99016) Istat
         RETURN
      END IF

      !     Create permanent section

      k = KPerm + NPerm - 1
      DO i = KPerm, k
         Ifltab(i) = 0
      END DO

      !     Set 'ZDSS' at the first location in the file
      CALL chrhol(CDss, 1, NDssc, Ifltab(KDss), 1)
      Ifltab(KNrecs) = 0
      Ifltab(KSeqno) = 0
      Ifltab(KDead) = 0
      Ifltab(KMxrec) = 0
      CALL chrhol(CVers, 1, NVersc, Ifltab(KVers), 1)

      !     If the file is new because it is being squeezed, keep
      !     the old file date.
      IF (LFdate) THEN
         CALL chrhol(CFdate, 1, NDatec, Ifltab(KCreat), 1)
         LFdate = .FALSE.
      ELSE
         CALL chrhol(CDate, 1, NDatec, Ifltab(KCreat), 1)
      END IF

      !     Save the last written date and time in the perm section
      CALL chrhol(CDate, 1, NDatec, Ifltab(KLwdat), 1)
      CALL chrhol(CTime, 1, NTimec, Ifltab(KLwtim), 1)

      !     Set the file size, and structure (via ZSET or default)
      CALL zfsize(Ifltab)

      !     If this structre uses a hash table, set aside space for it
      IF (Ifltab(KTable) == 1) THEN
         Ifltab(KBnrem) = Ifltab(KBnblk)
         isize = int(Ifltab(KHash)) + NPerm
         Ifltab(KAfbin) = 1
         Ifltab(KAfbin) = Ifltab(KAfbin) + isize
         !     Set aside space for the first set of pathname bins
         !     Keep the path bins on record boundaries
         !     This will waste a little space, but improve speed significantly
         !     E.g., starting at words 1 or 225 or 449 or 673 on the Harris,
         !     word 1 on the PC, or where the bin size equals the NBSIZE
         CALL zgetrw(Ifltab(KAfbin), irec, iwrd)
         !     I = (IWRD-2) / INT(IFLTAB(KBNSIZ))
         !     JWRD = ((I + 1) * INT(IFLTAB(KBNSIZ))) + 1
         !     ISIZE = JWRD - IWRD
         !     IFLTAB(KAFBIN) = IFLTAB(KAFBIN) + ISIZE
         IF (iwrd/=1) THEN
            jrec = irec + 1
            CALL zgetad(Ifltab(KAfbin), jrec, 1)
         END IF
         Ifltab(KAnbin) = Ifltab(KAfbin)
         Ifltab(KFsize) = Ifltab(KAfbin)
         isize = Ifltab(KBnblk) * Ifltab(KBnsiz)
         Ifltab(KFsize) = Ifltab(KFsize) + isize

      ELSE

         !     This structrue does not use a hash table.  The has points
         !     directly to the first pathname bin for that has code.
         !     Set aside space equal to the hash size time the bin size
         Ifltab(KBnrem) = 0
         Ifltab(KAfbin) = NPerm + 1
         !     Keep the path bins on record boundaries
         !     This will waste a little space, but improve speed significantly
         !     E.g., starting at words 1 or 225 or 449 or 673 on the Harris,
         !     word 1 on the PC, or where the bin size equals the NBSIZE
         CALL zgetrw(Ifltab(KAfbin), irec, iwrd)
         !     I = (IWRD-2) / INT(IFLTAB(KBNSIZ))
         !     JWRD = ((I + 1) * INT(IFLTAB(KBNSIZ))) + 1
         !     ISIZE = JWRD - IWRD
         !     IFLTAB(KAFBIN) = IFLTAB(KAFBIN) + ISIZE
         IF (iwrd/=1) THEN
            jrec = irec + 1
            CALL zgetad(Ifltab(KAfbin), jrec, 1)
         END IF
         Ifltab(KAnbin) = Ifltab(KAfbin)
         isize = (Ifltab(KHash) - 1) * Ifltab(KBnsiz)
         Ifltab(KAnbin) = Ifltab(KAnbin) + isize
         Ifltab(KFsize) = Ifltab(KAfbin)
         isize = Ifltab(KHash) * Ifltab(KBnsiz)
         Ifltab(KFsize) = Ifltab(KFsize) + isize
      END IF

      !     Iniitalize efficiency variables
      Ifltab(KBins) = 0
      Ifltab(KHused) = 0
      Ifltab(KBover) = 0
      Ifltab(KMaxph) = 0

      Ifltab(KCompi) = 0
      Ifltab(KCompn) = 0

      Ifltab(KItsin) = 50
      Ifltab(KItsda) = 100
      Ifltab(KItsmo) = 100
      Ifltab(KItsye) = 100
      Ifltab(KItsde) = 100
      Ifltab(KItsce) = 100

      !     Write permanent section to the file with zero file size
      !     This prevents reads for ZPTREC, and protects the file in
      !     case an abort occurs before the open is complete
      ifsize = Ifltab(KFsize)
      Ifltab(KFsize) = 0
      Ifltab(KBsadd) = 0
      nadd = 1
      CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .TRUE.)
      !     Dump the buffer to disk
      n = JBuff
      CALL zbdump(Ifltab, 1)
      JBuff = n
      JCrec(JBuff) = 1
      LSbuff(JBuff) = .TRUE.
      Ifltab(KFsize) = ifsize

      IF (Ifltab(KTable) == 1) THEN
         !     Write a zerored Hash Table
         nadd = nadd + NPerm
         jsize = -(Ifltab(KHash))
         CALL zptrec(Ifltab, IZero, jsize, nadd, .FALSE.)

         !     Write the first pathname bin block
         isize = Ifltab(KBnblk) * Ifltab(KBnsiz)
         CALL zptrec(Ifltab, isize, -1, Ifltab(KAfbin), .FALSE.)

      ELSE
         !     This is a structure 2 type file -
         !     Write all pathanme bins to the file (takes a while!)
         isize = Ifltab(KHash) * Ifltab(KBnsiz)
         CALL zptrec(Ifltab, isize, -1, Ifltab(KAfbin), .FALSE.)
      END IF

      Ifltab(KFilew) = 0

      !     Re-write permanent section to the file with correct file size
      nadd = 1
      CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .FALSE.)

      CALL zbdump(Ifltab, 1)

      IF (MLevel >= 1) WRITE(MUnit, 99015) cname(1:ilen), iunit, CVers(1:NVersc)
      99015 FORMAT(t5, "-----DSS---ZOPEN:  New File Opened,  File: ", a, /, t24, "Unit:", i4, &
            ";  DSS Version: ", a)

   END IF

   !     If this file has been set in a write lock mode,
   !     read in physical records 1 and 2, then lock them.

   100 IF (LWlock) THEN
      !     Be sure that we have no more than two records locked at this time
      !     (from other file(s))
      j = 0
      DO i = 1, MXBUFF
         IF (LOckbf(i)) j = j + 1
      END DO

      IF (j <= 2) THEN
         !     Write to the file a flag indicating Write Lock on,
         !     in case there is an abort, we will know the file size is unknown!!
         ifsize = Ifltab(KFsize)
         Ifltab(KFsize) = -1357
         nadd = 1
         CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .FALSE.)
         CALL zbdump(Ifltab, 1)
         Ifltab(KFsize) = ifsize
         !     Now lock records 1 and 2
         nadd = 1
         CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .TRUE.)
         LOckbf(JBuff) = .TRUE.
         jrec = 2
         CALL zgetad(nadd, jrec, 1)
         CALL zgtrec(Ifltab, INfo, 1, nadd, .TRUE.)
         LOckbf(JBuff) = .TRUE.
         Ifltab(KWlock) = 1
      END IF

   END IF

   LSzset = .FALSE.
   LStabl = .FALSE.
   LExcl = .FALSE.
   LWlock = .FALSE.
   LReado = .FALSE.
   NSize = 0
   IHsize = 0
   Ifltab(KComp) = 0
   Ifltab(KBsadd) = Ifltab(KFsize)
   CSize = " "

   ! *********** Beta Test Information **************
   !     CALL ASSIGX (147, 'SYS6*BETAINFO', I)
   !     IF (I.NE.0) THEN
   !     CALL WAITS (0.5)
   !     CALL ASSIGX (147, 'SYS6*BETAINFO', I)
   !     ENDIF
   !     IF (I.EQ.0) THEN
   !     OPEN (UNIT=147,IOSTAT=J)
   !     IF (J.EQ.0) THEN
   !     CALL WIND (147)
   !     IF (CTEMP(1:1).EQ.'6') THEN
   !     CTEMP = 'Old'
   !     ELSE
   !     CTEMP = 'New'
   !     ENDIF
   !     IF (IFLTAB(KEXCL).EQ.1)  CTEMP(6:6) = 'E'
   !     IF (IFLTAB(KWLOCK).EQ.1) CTEMP(7:7) = 'W'
   !     IF (IFLTAB(KREADO).EQ.1) CTEMP(8:8) = 'R'
   !     CALL PRGNAM (CPRGN)
   !     WRITE (147,840) CNAME(1:17), CTEMP(1:8), IFLTAB(KTABLE),
   !    * IFLTAB(KHASH), CDATE, CTIME, CVERS(1:4), CPRGN
   !840  FORMAT (A,1X,A,I4,I6,2X,A,1X,A,2X,A,2X,A)
   !     ENDIF
   !     CLOSE (UNIT=147)
   !     ENDIF
   ! ************************************************

   IF (MLevel >= 10) WRITE(MUnit, 99016) Istat

   RETURN
   99013 FORMAT(//, " ***** DSS: Incompatiable DSS Software Versions *****", /, &
         " The File Specified is Version ", a, /" This Software is Version ", a, &
         /" These Versions are Incompatiable - Please Update", &
         " Your DSS File, or this Program", //)
   99016 FORMAT(t3, "-----DSS---Debug; Exit ZOPEN;  Status:", i4)
END SUBROUTINE zopen
