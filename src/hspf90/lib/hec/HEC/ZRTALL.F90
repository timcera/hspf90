SUBROUTINE zrtall(Ifltab)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdsscz_state
   USE hec_zdsscm_state
   USE hec_zdssbz_state
   USE hec_zdssnz_state
   USE hec_zdssiz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   !
   ! Local variable declarations
   !
   CHARACTER(85) :: cpath
   INTEGER :: i, jjbuff, jjrec, nbin, nbnsiz, np, npath
   INTEGER(KIND=INT32) :: iadd, nadd
   EXTERNAL chrhol, hol2ch, zerror, zgetag, zgtrec, zmultu, zptrec
   !
   ! End of declarations
   !

   !     Retags all tags in a DSS file according to the tag
   !     scheme set in the permanent section of the file.

   !     Written by Bill Charley at HEC, 1989.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSCM

   !ADD C.ZDSSBZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IADD, NADD

   !     INTEGER IFLTAB(*)

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZRTALL;  Unit:", i4)
   LTwcat = .FALSE.

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZRTALL", 0, Ifltab(1), " ", 0, " ", 0)

   CALL zmultu(Ifltab, .TRUE.)

   !     Get the first pathname bin address
   IF (Ifltab(KTable) == 1) THEN
      nbin = Ifltab(KBnblk)
   ELSE IF (Ifltab(KTable) == 2) THEN
      nbin = Ifltab(KHash)
   ELSE
      !     We should never get here
      CALL zerror(Ifltab, 100, "ZRTALL", 0, Ifltab(KTable), " ", 0, " ", 0)
   END IF

   !     Get the address of the first bin
   iadd = Ifltab(KAfbin)
   jjbuff = 1
   jjrec = -2

   !     Now read all pathname bins from the file

   !     Read the pathname bin
   !     Release the previous record
   100 IF (JCrec(jjbuff) == jjrec) LSbuff(jjbuff) = .FALSE.
   nbnsiz = Ifltab(KBnsiz)
   CALL zgtrec(Ifltab, IPnbin, nbnsiz, iadd, .TRUE.)
   !     This next lines keeps that area in memory while we read elsewhere
   jjbuff = JBuff
   jjrec = JCrec(JBuff)

   JPnbin = 1

   !     Loop through bin, looking for pathnames
   !     Any more pathnames left?
   Loop_1_1: DO WHILE (IPnbin(JPnbin)/=0)
      !     Yes - Compute the number of integer words in the pathname
      NPpwrd = ((IPnbin(JPnbin + KBnpat) - 1) / NCpw) + 1
      NPmwrd = ((IPnbin(JPnbin + KBnpat) - 1) / NCmw) + 1

      !     Record status good? (not deleted or renamed?)
      IF (IPnbin(JPnbin) == 1) THEN

         !     Get pathname and pathname length
         npath = IPnbin(JPnbin + KBnpat)
         CALL hol2ch(IPnbin(JPnbin + KBpath), cpath, NPmwrd)

         CALL zgetag(Ifltab, cpath(1:npath), CTag)

         CALL chrhol(CTag, 1, NTagc, IPnbin(JPnbin + NPpwrd + KBtag), 1)
         i = Ifltab(KBnsiz)
         CALL zptrec(Ifltab, IPnbin, i, iadd, .FALSE.)

         !     Get Information Block
         nadd = IPnbin(JPnbin + NPpwrd + KBainf)
         CALL zgtrec(Ifltab, INfo, NInfo + NPpwrd, nadd, .FALSE.)

         !     Double Check that this is the correct pathname
         IF (npath/=INfo(KInpat)) THEN

            np = INfo(KInpat)
            CALL zerror(Ifltab, 11, "ZRTALL", np, iadd, cpath, npath, " ", np)
            RETURN
         ELSE

            !     Set record information block status flag
            CALL chrhol(CTag, 1, NTagc, INfo(NPpwrd + KItag), 1)
            CALL zptrec(Ifltab, INfo, NInfo + NPpwrd, nadd, .FALSE.)
         END IF

      ELSE IF (IPnbin(JPnbin) == -1) THEN
         !     No more space in this block, read the next one
         EXIT Loop_1_1
      END IF

      !     Update the bin pointer (to next possible pathname location
      !     within this block).
      JPnbin = JPnbin + NPpwrd + NLbin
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
      IF (IPnbin(i) == 0) GOTO 200
      iadd = IPnbin(i)
      nbin = Ifltab(KBnblk)
   ELSE
      !     More bins available within this block - get next one.
      iadd = iadd + Ifltab(KBnsiz)
   END IF

   !     Go back up and read next bin
   GOTO 100

   !     No more bins or pathnames left.  All done
   200 iadd = 1
   CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .TRUE.)
   CALL zmultu(Ifltab, .FALSE.)
   IF (MLevel >= 11) WRITE(MUnit, 99002)
   99002 FORMAT(t6, "-----DSS---Debug:  Exit  ZRTALL")
   RETURN

END SUBROUTINE zrtall
