SUBROUTINE znwrit(Ifltab, Cpath, Npath, Nihead, Nchead, Nuhead, Ndata)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         kperm, &
         knrecs, &
         kfsize, &
         klwdat, &
         klwtim, &
         ktable, &
         kbnsiz, &
         kfilew, &
         kiqual, &
         klpatl, &
         kbstat, &
         kbnpat, &
         kbpath, &
         kbainf, &
         kbnhea, &
         kbndat, &
         kbtype, &
         kblnda, &
         kbtag, &
         kiflag, &
         kicomp, &
         kbsadd, &
         kistat, &
         kinpat, &
         kipath, &
         kipass, &
         kmxprt, &
         kires, &
         kiadat, &
         kilnda, &
         kindat, &
         kitype, &
         kiver, &
         kiprog, &
         kidate, &
         kitime, &
         kitag, &
         kiaihe, &
         kinihe, &
         kiache, &
         kinche, &
         kiauhe, &
         kinuhe, &
         kiprec, &
         kbhash, &
         kbins, &
         khused, &
         kmaxph, &
         kmaxhc
   USE hec_zdsscz_state, ONLY: ctime, &
         cdate, &
         cprog, &
         crntag, &
         ctag
   USE hec_zdssnz_state, ONLY: &
         nprogc, &
         ntagc, &
         ntag, &
         npflag, &
         ndatec, &
         ntimec, &
         nperm, &
         nlbin, &
         ninfo, &
         nldata, &
         icomp, &
         iqual, &
         npass
   USE hec_zdsslz_state, ONLY: lintab
   USE hec_zdssiz_state, ONLY: &
         ipbadd, &
         ipnbin, &
         info, &
         ihash, &
         jpnbin, &
         nppwrd, &
         npmwrd, &
         iploop, &
         irenam, &
         irntyp, &
         ibver, &
         itype, &
         iprec
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(IN) :: Npath
   INTEGER, INTENT(IN) :: Nihead
   INTEGER, INTENT(IN) :: Nchead
   INTEGER, INTENT(IN) :: Nuhead
   INTEGER, INTENT(IN) :: Ndata
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: ctpath
   INTEGER :: i, imxprt, isize, j
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER(KIND=INT32) :: nadd
   EXTERNAL ch2hol, chrhol, gethol, puthol, zgetag, znwbin, zptrec, zupath
   !
   ! End of declarations
   !

   !     Main routine for writing a new record to a DSS file
   !     Not User callable (use ZWRITX)

   !     Written by Bill Charley, HEC, June 1989

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), NADD

   !     INTEGER IFLTAB(*)

   IF (MLevel >= 12) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath(1:Npath), Nihead, Nchead, Nuhead, &
         Ndata
   99001 FORMAT(/, t10, "-----DSS---Debug: Enter ZNWRIT,  Unit:", i4, /, /, t12, "Pathname: ", a, /&
         , &
         t12, "NIHEAD:", i5, ", NCHEAD:", i5, ", NUHEAD:", i5, ", NDATA:", i5)

   Ifltab(KBsadd) = Ifltab(KFsize)
   ctpath = Cpath

   !     Clear Last Pathname not found in ZCHECK
   Ifltab(KLpatl) = -1
   !     Update effiency information variables
   IF (IPloop == 0) THEN
      Ifltab(KHused) = Ifltab(KHused) + 1
      IF (Ifltab(KTable) == 2) Ifltab(KBins) = Ifltab(KBins) + 1
   END IF
   IF (IPloop > Ifltab(KMaxph)) THEN
      Ifltab(KMaxph) = IPloop
      Ifltab(KMaxhc) = IHash
   END IF

   !     Get maximum part lengths for file
   IF (Cpath(1:1) == "/") THEN
      CALL zupath(Cpath(1:Npath), ibpart, iepart, ilpart, j)
      IF (j == 0) THEN
         DO i = 1, 6
            CALL gethol(Ifltab(KMxprt), i, imxprt)
            IF (ilpart(i) > imxprt) THEN
               imxprt = ilpart(i)
               CALL puthol(Ifltab(KMxprt), i, imxprt)
            END IF
         END DO
      END IF
   END IF

   !     Write new pointers

   !     If this pathname's hash code was not in the hash table
   !     create a new bin, and save that bin's address in the table
   IF (.NOT.LIntab) THEN

      !     Write a new pathname bin
      IF (MLevel >= 14) WRITE(MUnit, *) "-ZNWRIT:  Write new path bin"
      CALL znwbin(Ifltab)

      !     Write address of new pathname bin to hash location in table
      IF (MLevel >= 14) WRITE(MUnit, *) "-ZNWRIT:  Save bin add in index"
      nadd = NPerm + IHash
      CALL zptrec(Ifltab, IPbadd, 1, nadd, .TRUE.)

   ELSE

      !     A hash code already there (or file structure 2).  Make
      !     sure that there is space in the bin for this pathname.
      i = JPnbin + NPpwrd + NLbin + 2
      IF (i > Ifltab(KBnsiz)) THEN
         !     No more space in this bin - create a new bin
         IF (MLevel >= 14) WRITE(MUnit, *) "-ZNWRIT:  Add another path bin"
         IPnbin(JPnbin) = -1
         CALL znwbin(Ifltab)
      END IF
   END IF

   !     Save information about this record in the pathname bin
   IPnbin(JPnbin + KBstat) = 1
   IPnbin(JPnbin + KBnpat) = Npath
   CALL ch2hol(ctpath, IPnbin(JPnbin + KBpath), NPmwrd)
   !     Point to new data area, which will start at end of file
   IPnbin(JPnbin + NPpwrd + KBainf) = Ifltab(KFsize)
   IPnbin(JPnbin + NPpwrd + KBnhea) = Nuhead
   IPnbin(JPnbin + NPpwrd + KBndat) = Ndata
   IF (NLdata > 0) THEN
      IPnbin(JPnbin + NPpwrd + KBlnda) = NLdata
   ELSE
      IPnbin(JPnbin + NPpwrd + KBlnda) = Ndata
   END IF
   IPnbin(JPnbin + NPpwrd + KBhash) = IHash

   IPnbin(JPnbin + NPpwrd + KBtag + 1) = 0
   IF (IRenam == 0) THEN
      Ifltab(KNrecs) = Ifltab(KNrecs) + 1
      IPnbin(JPnbin + NPpwrd + KBtype) = IType
      !     Generate a tag
      IF (ichar(CTag(1:1)) < 32) CTag = " "
      IF (CTag(1:1) == " ") CALL zgetag(Ifltab, Cpath(1:Npath), CTag)
      !     Be sure tag has no non-printable characters in it!
      DO i = 1, NTagc
         IF (ichar(CTag(i:i)) < 32) CTag(i:i) = " "
      END DO
      CALL chrhol(CTag, 1, NTagc, IPnbin(JPnbin + NPpwrd + KBtag), 1)
   ELSE
      IPnbin(JPnbin + NPpwrd + KBtype) = IRntyp
      CALL chrhol(CRntag, 1, NTagc, IPnbin(JPnbin + NPpwrd + KBtag), 1)
   END IF

   !     Now store this bin with the new information
   IF (MLevel >= 14) WRITE(MUnit, *) "-ZNWRIT:  Store path bin"
   i = int(Ifltab(KBnsiz))
   CALL zptrec(Ifltab, IPnbin(1), i, IPbadd, .TRUE.)

   !     Now create the information block

   !     Update the file size to include this new block
   Ifltab(KFsize) = Ifltab(KFsize) + NInfo + NPpwrd
   !     Store the pathname
   INfo(KIflag) = NPflag
   INfo(KIstat) = 1
   INfo(KInpat) = Npath
   CALL ch2hol(ctpath, INfo(KIpath), NPmwrd)

   IF (IRenam == 0) THEN
      !     Store the header array location and length
      INfo(NPpwrd + KIaihe) = Ifltab(KFsize)
      INfo(NPpwrd + KInihe) = Nihead
      Ifltab(KFsize) = Ifltab(KFsize) + Nihead
      INfo(NPpwrd + KIache) = Ifltab(KFsize)
      INfo(NPpwrd + KInche) = Nchead
      Ifltab(KFsize) = Ifltab(KFsize) + Nchead
      INfo(NPpwrd + KIauhe) = Ifltab(KFsize)
      INfo(NPpwrd + KInuhe) = Nuhead
      Ifltab(KFsize) = Ifltab(KFsize) + Nuhead
      !     Store the data array location and length
      INfo(NPpwrd + KIadat) = Ifltab(KFsize)
      INfo(NPpwrd + KIndat) = Ndata
      IF (NLdata > 0) THEN
         INfo(NPpwrd + KIlnda) = NLdata
      ELSE
         INfo(NPpwrd + KIlnda) = Ndata
      END IF
      Ifltab(KFsize) = Ifltab(KFsize) + Ndata
      !     Store the data type, version number, date, time, and tag
      INfo(NPpwrd + KItype) = IType
      !     Compression flag (set to 0 for no compression)
      INfo(NPpwrd + KIcomp) = IComp
      !     Alternative flag, usually used for data quality
      INfo(NPpwrd + KIqual) = IQual
      INfo(NPpwrd + KIver) = IBver
      CALL chrhol(CProg, 1, NProgc, INfo(NPpwrd + KIprog), 1)
      CALL chrhol(CDate, 1, NDatec, INfo(NPpwrd + KIdate), 1)
      CALL chrhol(CTime, 1, NTimec, INfo(NPpwrd + KItime), 1)
      INfo(NPpwrd + KItag + NTag - 1) = 0
      CALL chrhol(CTag, 1, NTagc, INfo(NPpwrd + KItag), 1)
      DO i = 1, NPass
         INfo(NPpwrd + KIpass + i - 1) = 0
      END DO
      INfo(NPpwrd + KIprec) = IPrec
      INfo(NPpwrd + KIres) = 0

   END IF

   !     Store the information block
   isize = NPpwrd + NInfo
   IF (MLevel >= 14) WRITE(MUnit, *) "-ZNWRIT:  Store info block"
   CALL zptrec(Ifltab, INfo(1), isize, IPnbin(JPnbin + NPpwrd + KBainf), .TRUE.)

   IF (Ifltab(KFilew) == 1) THEN
      CALL chrhol(CDate, 1, NDatec, Ifltab(KLwdat), 1)
      CALL chrhol(CTime, 1, NTimec, Ifltab(KLwtim), 1)
      Ifltab(KFilew) = 0
   END IF

   nadd = 1
   IF (MLevel >= 14) WRITE(MUnit, *) "-ZNWRIT:  Update root"
   CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .TRUE.)

   !     Reset flags
   NLdata = -1
   IType = 0
   IComp = 0
   IQual = 0
   CTag = " "
   IRenam = 0
   IF (MLevel >= 12) WRITE(MUnit, 99002)
   99002 FORMAT(t8, "-----DSS---Debug: EXIT ZNWRIT")

END SUBROUTINE znwrit
