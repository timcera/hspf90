!     SUBROUTINE ZCHEC6 ( IFLTAB, CPATH, NPATH, NHEAD, NDATA, LFOUND)

SUBROUTINE zcheck(Ifltab, Cpath, Npath, Nhead, Ndata, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         khash, &
         ktable, &
         kbnsiz, &
         kafbin, &
         kpnhea, &
         kpndat, &
         klpfou, &
         kintab, &
         kainfo, &
         kdtype, &
         klpatl, &
         klpath, &
         kbnpat, &
         kbpath, &
         kbainf, &
         kbnhea, &
         kbndat, &
         kbtype, &
         kiflag, &
         kistat, &
         kpadd, &
         kpjbin
   USE hec_zdsslz_state, ONLY: lintab, &
         lwrite, &
         lundel, &
         lbwrit
   USE hec_zdssnz_state, ONLY: npflag, &
         nperm, &
         nlbin, &
         nsize, &
         ncmw, &
         ncpw
   USE hec_zdssiz_state, ONLY: ipbadd, &
         ipnbin, &
         info, &
         ihash, &
         jpnbin, &
         nppwrd, &
         npmwrd, &
         iploop
   USE hec_zdsscz_state, ONLY: ckpath
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(INOUT) :: Cpath
   INTEGER, INTENT(IN) :: Npath
   INTEGER, INTENT(OUT) :: Nhead
   INTEGER, INTENT(OUT) :: Ndata
   LOGICAL, INTENT(OUT) :: Lfound
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: clpath
   INTEGER :: i, ich, isize, mhash, n, nbwpat
   INTEGER(KIND=INT32) :: iadd
   EXTERNAL ch2hol, hol2ch, zabort, zerror, zgtrec, zhash, zptrec
   !
   ! End of declarations
   !

   !     Basic subroutine to find location of pathname record in
   !     DSS file.  Returns the length of the header and data
   !     areas.  The location of the record is passed back to ZWRITE
   !     and ZREAD via commons.

   !     Written by Bill Charley at HEC, 1988.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IADD
   !     INTEGER IFLTAB(*)

   IF (MLevel >= 12) WRITE(MUnit, 99001) Ifltab(KUnit), Npath, Cpath
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZCHECK;  Unit:", i4, ",  NPATH:", i4, /, t4, &
         "Pathname: ", a)

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZCHECK", 0, Ifltab, " ", 0, " ", 0)

   IF (LBwrit) THEN

      WRITE(MUnit, 99002)
      99002 FORMAT(/, " -----DSS---ZCHECK:  **** ERROR;  Uncompleted", " Buffered Write ****", /, &
            " (All Buffered Writes MUST be", " Completed prior to any other DSS call.)", /)
      CALL zabort(Ifltab, 60, "ZCHECK", 0, Ifltab(KUnit), " ")
      RETURN
   ELSE

      !     Initialization
      Lfound = .FALSE.
      Ndata = 0
      Nhead = 0
      NPmwrd = (Npath - 1) / NCmw + 1
      NPpwrd = (Npath - 1) / NCpw + 1

      !     IPLOOP counts how many paths have this hash code - for
      !     information only (effiency of the file)
      IPloop = 0

      !     Force all characters in the pathname to be upper case
      DO i = 1, Npath
         ich = ichar(Cpath(i:i))
         IF (ich < 32) THEN
            Cpath(i:i) = "?"
            IF (MLevel >= 9) WRITE(MUnit, *) "Illegal Pathname Character at ", i, ich
         ELSE IF (ich > 96) THEN
            IF (ich < 123) Cpath(i:i) = char(ich - 32)
            IF (MLevel >= 9) WRITE(MUnit, *) "Lowercase Pathname Character at ", i, ich
         END IF
      END DO

      !     Save the pathname
      CKpath = Cpath(1:Npath)

      !     Check to see if the last pathname accessed is the same one -
      !     Are they the same length?
      IF (Npath == Ifltab(KLpatl)) THEN

         !     Yes - Compare Pathnames
         CALL hol2ch(Ifltab(KLpath), clpath, NPmwrd)
         IF (CKpath(1:Npath) == clpath(1:Npath)) THEN
            LIntab = .FALSE.
            IF (Ifltab(KIntab) == 1) LIntab = .TRUE.
            !     Was the Found flag set to Found
            IF (Ifltab(KLpfou) == 1) THEN
               IF (MLevel >= 12) WRITE(MUnit, 99003) "Found"
            ELSE
               IF (MLevel >= 12) WRITE(MUnit, 99003) "NOT Found"
               !     On a write, force the file to be read so the correct
               !     hash code and table flag is set.
               IF (.NOT.(LWrite)) GOTO 300
               GOTO 50
            END IF

            !     If another record from a different unit has been accessed in
            !     the mean time, reload this pathname bin
            IPbadd = Ifltab(KPadd)
            JPnbin = Ifltab(KPjbin)
            NSize = Ifltab(KBnsiz)
            CALL zgtrec(Ifltab, IPnbin(1), NSize, IPbadd, .FALSE.)

            !     Now double check to ensure the file has not changed
            IF (.NOT.((IPnbin(JPnbin) == 0) .OR. ((IPnbin(JPnbin) == 2.0) .AND. (.NOT.LUndel)))) &
                  THEN
               IF (Npath == IPnbin(JPnbin + KBnpat)) THEN

                  Lfound = .TRUE.
                  !     Report back the header and data length
                  Nhead = Ifltab(KPnhea)
                  Ndata = Ifltab(KPndat)
                  GOTO 300
               END IF
            END IF
         END IF
      END IF

      !     No - Check the normal way

      50 LIntab = .FALSE.

      !     Decode the Pathname
      mhash = Ifltab(KHash)
      CALL zhash(CKpath, Npath, mhash, IHash)

      !     If a Hash table is used, read the address for this hash code
      IF (Ifltab(KTable) == 1) THEN
         iadd = NPerm + IHash
         CALL zgtrec(Ifltab, IPbadd, 1, iadd, .FALSE.)
         IF (MLevel >= 10) WRITE(MUnit, 99004) IPbadd
         99004 FORMAT(t12, "Table address:", i8)
         !     Does a pathname bin exist for this hash code?  (Exit if no)
         IF (IPbadd == 0) GOTO 200

      ELSE IF (Ifltab(KTable) == 2) THEN

         !     If no Hash table is used (type 2), read the bin directly
         IPbadd = ((IHash - 1) * Ifltab(KBnsiz)) + Ifltab(KAfbin)

      ELSE
         !     Should not get here
         WRITE(MUnit, *) " IFLTAB CORRUPT IN ZCHECK, KTABLE DOES NOT MATCH"
         CALL zabort(Ifltab, 100, "ZCHECK", 0, Ifltab(KTable), " ")
      END IF

      !     This Hash Code is in the table
      LIntab = .TRUE.
   END IF

   !     Read the pathname bin
   100 isize = Ifltab(KBnsiz)
   CALL zgtrec(Ifltab, IPnbin, isize, IPbadd, .FALSE.)
   JPnbin = 1

   !     Loop through the pathname bin, looking for this pathname
   !     Any more pathnames left?
   Loop_1_1: DO WHILE (IPnbin(JPnbin)/=0)

      !     Yes - See if it is the correct one.
      IPloop = IPloop + 1
      nbwpat = ((IPnbin(JPnbin + KBnpat) - 1) / NCpw) + 1
      IF ((IPnbin(JPnbin) == 1) .OR. (LUndel .AND. (IPnbin(JPnbin) == 2))) THEN

         !     Check the length of the pathname
         IF (Npath == IPnbin(JPnbin + KBnpat)) THEN
            !     Same length - check the pathnames
            CALL hol2ch(IPnbin(JPnbin + KBpath), clpath, NPmwrd)
            IF (CKpath(1:Npath) == clpath(1:Npath)) THEN
               !     Same Pathnames - record found.  Report NHEAD and NDATA
               Lfound = .TRUE.
               Nhead = IPnbin(JPnbin + KBnhea + nbwpat)
               Ndata = IPnbin(JPnbin + KBndat + nbwpat)
               !     Save this pathname's name and location
               Ifltab(KPadd) = IPbadd
               Ifltab(KPjbin) = JPnbin
               Ifltab(KAinfo) = IPnbin(JPnbin + KBainf + nbwpat)
               Ifltab(KDtype) = IPnbin(JPnbin + KBtype + nbwpat)
               Ifltab(KPnhea) = Nhead
               Ifltab(KPndat) = Ndata
               Ifltab(KLpfou) = 1
               Ifltab(KIntab) = 1
               Ifltab(KLpatl) = Npath
               CALL ch2hol(CKpath, Ifltab(KLpath), NPmwrd)

               GOTO 300
            END IF
         END IF

         !     Is this the same record, and it was deleted earlier??
      ELSE IF ((IPnbin(JPnbin) == 2) .AND. (LWrite)) THEN
         !     Check the length of the pathname
         IF (Npath == IPnbin(JPnbin + KBnpat)) THEN
            !     Same length - check the pathnames
            CALL hol2ch(IPnbin(JPnbin + KBpath), clpath, NPmwrd)
            IF (CKpath(1:Npath) == clpath(1:Npath)) THEN
               !     Yes - re-mark record as unaccessible!
               IPnbin(JPnbin) = 4
               CALL zptrec(Ifltab, IPnbin, isize, IPbadd, .FALSE.)
               CALL zgtrec(Ifltab, INfo, 2, IPnbin(JPnbin + NPpwrd + KBainf), .FALSE.)
               IF ((INfo(KIflag) == NPflag) .AND. (INfo(KIstat) == 2)) THEN
                  INfo(KIstat) = 4
                  CALL zptrec(Ifltab, INfo, 2, IPnbin(JPnbin + NPpwrd + KBainf), .FALSE.)
               END IF
            END IF
         END IF

      ELSE IF (IPnbin(JPnbin) == -1) THEN
         !     No more paths in this bin (bin full) - go to next path bin
         n = Ifltab(KBnsiz) - 1
         IPbadd = IPnbin(n)
         GOTO 100
      END IF
      !     Check next path in block (unless no more)
      JPnbin = JPnbin + nbwpat + NLbin
      IF (JPnbin > (Ifltab(KBnsiz) - 2)) EXIT Loop_1_1
   END DO Loop_1_1

   !     Record Not Found - remember Pathname
   200 Ifltab(KLpfou) = 0
   IF (LIntab) THEN
      Ifltab(KIntab) = 1
   ELSE
      Ifltab(KIntab) = 0
   END IF
   Ifltab(KLpatl) = Npath
   CALL ch2hol(CKpath, Ifltab(KLpath), NPmwrd)

   300 IF (MLevel >= 12) WRITE(MUnit, 99005) Ifltab(KUnit), Lfound, LIntab
   99005 FORMAT(t8, "-----DSS---Debug:  Exit ZCHECK", /, t10, "Unit:", i4, "  Found: ", l1, &
         "  In table: ", l1)

   RETURN
   99003 FORMAT(t10, "-*- Record Previously Checked: ", a, "  -*-")

END SUBROUTINE zcheck
