SUBROUTINE zudall(Ifltab, Junit)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         kperm, &
         knrecs, &
         kdead, &
         khash, &
         ktable, &
         kbnblk, &
         kbnsiz, &
         kafbin, &
         kbnpat, &
         kbpath, &
         kbainf, &
         kbnhea, &
         kbndat, &
         kiflag, &
         kistat
   USE hec_zdssnz_state, ONLY: nperm, &
         nlbin, &
         ninfo, &
         ncmw, &
         ncpw
   USE hec_zdssiz_state, ONLY: ipnbin, &
         info, &
         jpnbin, &
         nppwrd, &
         npmwrd
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Junit
   !
   ! Local variable declarations
   !
   CHARACTER(85) :: cpath
   INTEGER :: i, nbin, ndata, nhead, npath
   INTEGER(KIND=INT32) :: iadd, jadd
   LOGICAL :: lfound
   EXTERNAL hol2ch, zerror, zgtrec, zmultu, zptrec
   !
   ! End of declarations
   !

   !     Undelete all records in a DSS file that have previously
   !     been deleted (prior to being removed by a squeeze).

   !     Written by Bill Charley at HEC, 1988.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IADD, JADD

   !     INTEGER IFLTAB(*)

   IF (MLevel >= 12) WRITE(MUnit, 99001)
   99001 FORMAT(t8, "-----DSS---Debug: Enter ZUDALL")

   !     IF (IFLTAB(1).NE.6) THEN
   !     WRITE (MUNIT, *)'ZUDALL:  DSS file is not version 6!'
   !     WRITE (MUNIT, *)'Can only undelete with version 6 files'
   !     RETURN
   !     ENDIF

   !     Lock file, and read the permanent section
   CALL zmultu(Ifltab, .TRUE.)
   lfound = .FALSE.

   !     Get the first pathname bin address
   IF (Ifltab(KTable) == 1) THEN
      nbin = Ifltab(KBnblk)
   ELSE IF (Ifltab(KTable) == 2) THEN
      nbin = Ifltab(KHash)
   ELSE
      !     We should never get here
      CALL zerror(Ifltab, 100, "ZUDALL", 0, Ifltab(KTable), " ", 0, " ", 0)
   END IF

   !     Get the address of the first bin
   iadd = Ifltab(KAfbin)

   !     Now read all pathname bins from the file

   !     Read the pathname bin
   100 i = Ifltab(KBnsiz)
   CALL zgtrec(Ifltab, IPnbin, i, iadd, .FALSE.)
   JPnbin = 1

   !     Loop through bin, looking for pathnames
   !     Any more pathnames left?
   Loop_1_1: DO WHILE (IPnbin(JPnbin)/=0)
      !     Yes - Compute the number of integer words in the pathname
      NPpwrd = ((IPnbin(JPnbin + KBnpat) - 1) / NCpw) + 1
      NPmwrd = ((IPnbin(JPnbin + KBnpat) - 1) / NCmw) + 1

      !     Check the record status.
      IF (IPnbin(JPnbin) == 1) THEN
         !     Status OK.

      ELSE IF (IPnbin(JPnbin) == 2) THEN

         !     A deleted record.  Undelete it.

         npath = IPnbin(JPnbin + KBnpat)
         CALL hol2ch(IPnbin(JPnbin + KBpath), cpath, NPmwrd)
         nhead = IPnbin(JPnbin + KBnhea + NPpwrd)
         ndata = IPnbin(JPnbin + KBndat + NPpwrd)
         lfound = .TRUE.

         IF (Junit > 0) THEN
            WRITE(Junit, 99002) cpath(1:npath)
            99002 FORMAT(" ---ZUNDEL;  Available:  ", a)
            GOTO 150
         END IF

         !     Undelete bin status
         IPnbin(JPnbin) = 1
         !     Save it
         i = Ifltab(KBnsiz)
         CALL zptrec(Ifltab, IPnbin, i, iadd, .FALSE.)

         !     Change status in Information Block
         jadd = IPnbin(JPnbin + NPpwrd + KBainf)
         CALL zgtrec(Ifltab, INfo, KIstat, jadd, .FALSE.)
         IF (INfo(KIflag)/=-9753) THEN
            WRITE(MUnit, 99003) cpath(1:npath)
            99003 FORMAT(/, " -----DSS---ZUNDEL  ERROR:  Bad Address Detected", /, &
                  " Pathname: ", a &
                  , /)
            GOTO 150
         ELSE
            INfo(KIstat) = 1
            CALL zptrec(Ifltab, INfo, KIstat, jadd, .FALSE.)
         END IF

         !     Write informative message

         IF (MLevel >= 3) WRITE(MUnit, 99004) Ifltab(KUnit), cpath(1:npath)
         99004 FORMAT(1X, "-----DSS---ZUNDEL Unit", i4, ":  ", a)

         Ifltab(KNrecs) = Ifltab(KNrecs) + 1
         Ifltab(KDead) = Ifltab(KDead) - (NInfo + NPpwrd + nhead + ndata)

      ELSE IF (IPnbin(JPnbin) == -1) THEN
         !     No more space in this block, read the next one
         EXIT Loop_1_1
      END IF

      !     Update the bin pointer (to next possible pathname location
      !     within this block).
      150 JPnbin = JPnbin + NPpwrd + NLbin
      !     Is that pointer too large?
      !     Go back and look for next pathnme within this bin
      IF (JPnbin > (Ifltab(KBnsiz) - 2)) EXIT Loop_1_1
   END DO Loop_1_1

   !     At this point, there are no more pathnames in the current bin
   !     (or it is full and extends into another block).
   !     Read the next pathname bin
   nbin = nbin - 1
   !     Any more bins in this block?
   IF (nbin <= 0) THEN
      !     No - Get pointer to next bin block (section).
      !     Get location of pointers in bin
      i = Ifltab(KBnsiz)
      !     Any more bins in the DSS file? (Exit to 300 if no more).
      IF (IPnbin(i) == 0) THEN

         !     No more bins or pathnames left.  Store new dead area info
         IF (Junit <= 0) THEN
            iadd = 1
            CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .FALSE.)
         END IF
         IF (.NOT.lfound) WRITE(MUnit, 99005)
         99005 FORMAT(" ---ZUNDEL;  No records available to undelete.")
         CALL zmultu(Ifltab, .FALSE.)

         IF (MLevel >= 12) WRITE(MUnit, 99006)
         99006 FORMAT(t8, "-----DSS---Debug:  Exit ZUDALL")
         RETURN
      ELSE
         iadd = IPnbin(i)
         nbin = Ifltab(KBnblk)
      END IF
   ELSE
      !     More bins available within this block - get next one.
      iadd = iadd + Ifltab(KBnsiz)
   END IF

   !     Go back up and read next bin
   GOTO 100

END SUBROUTINE zudall
