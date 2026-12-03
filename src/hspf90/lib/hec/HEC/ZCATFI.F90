SUBROUTINE zcatfi(Ifltab, Lextnd, Lselca, Lcdcat, Ltonly, Lerr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         knrecs, &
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
         kbtype, &
         kbtag, &
         kiflag, &
         kistat, &
         kinpat, &
         kipath, &
         kilnda, &
         kitype, &
         kiver, &
         kiprog, &
         kidate, &
         kitime, &
         kitag, &
         kinuhe, &
         kbhash
   USE hec_zdsslz_state, ONLY: lcatst
   USE hec_zdsscm_state, ONLY: ltwcat
   USE hec_zdssbz_state, ONLY: jcrec, &
         jbuff, &
         lsbuff
   USE hec_zdssnz_state, ONLY: nprogc, &
         ntagc, &
         npflag, &
         ndatec, &
         ntimec, &
         nlbin, &
         ninfo, &
         ncmw, &
         ncpw
   USE hec_zdssiz_state, ONLY: ipnbin, &
         info, &
         izero, &
         jpnbin
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   LOGICAL, INTENT(INOUT) :: Lextnd
   LOGICAL, INTENT(INOUT) :: Lselca
   LOGICAL, INTENT(INOUT) :: Lcdcat
   LOGICAL, INTENT(INOUT) :: Ltonly
   LOGICAL, INTENT(INOUT) :: Lerr
   !
   ! Local variable declarations
   !
   CHARACTER(10) :: ccdate, ccprog, cctag, cctime
   CHARACTER(3) :: cdtype
   CHARACTER(85) :: cpath
   INTEGER :: i, idtype, ifun, ip, irstat, irvers, jjbuff, jjrec, n, nbin, nbmwpa, nbnsiz, nbpwpa, &
         ndata, nhead, npath
   INTEGER(KIND=INT32) :: iadd, jnpath, nadd, nrecs
   LOGICAL :: lmatch
   EXTERNAL chrwt, hol2ch, holchr, zerror, zgtrec, zmultu, zselca, ztagfi
   !
   ! End of declarations
   !

   !     Generate a catalog from a DSS file.
   !     This may either be an extended version or a short one.
   !     The extended one includes the last written date and time,
   !     the record version number, and the program that
   !     last wrote that record.

   !     The extended version takes substantially longer than the short.

   !     Written by Bill Charley at HEC, 1988.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSCM

   !ADD C.ZDSSBZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IADD, NADD

   !     INTEGER IFLTAB(*)

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZCATFI;  Unit:", i4)
   LTwcat = .FALSE.

   !     Read the permanent section of the file and lock the file
   CALL zmultu(Ifltab, .TRUE.)
   nrecs = Ifltab(KNrecs)
   cctag = " "
   jnpath = 0

   !     Set up the tag-hash code block
   CALL ztagfi(Ifltab, -1, nrecs, IZero, IZero)

   !     Unlock the file
   CALL zmultu(Ifltab, .FALSE.)

   !     Get the first pathname bin address
   IF (Ifltab(KTable) == 1) THEN
      nbin = Ifltab(KBnblk)
   ELSE IF (Ifltab(KTable) == 2) THEN
      nbin = Ifltab(KHash)
      !     We should never get here
   ELSE

      CALL zerror(Ifltab, 100, "ZCATFI", 0, Ifltab(KTable), " ", 0, " ", 0)
      RETURN
   END IF

   !     Print any catalog status message
   !     IF (LCATST) CALL CHRWT (MUNIT, CHAR(13)//CHAR(10)//'  0% Complete'
   !    * // ',      0 Records'// CHAR(13), 32)
   !     IF (LCATST) CALL CHRWT (MUNIT, '  0% Complete'
   !    * // ',      0 Records'// CHAR(13), 30)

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
      nbpwpa = ((IPnbin(JPnbin + KBnpat) - 1) / NCpw) + 1
      nbmwpa = ((IPnbin(JPnbin + KBnpat) - 1) / NCmw) + 1

      !     Record status good? (not deleted or renamed?)
      IF (IPnbin(JPnbin) == 1) THEN

         jnpath = jnpath + 1

         !     Yes.  Save this tag in the tag-hash code block
         IF (jnpath <= nrecs) THEN
            IF (jnpath < nrecs) THEN
               ifun = 0
            ELSE
               ifun = 1
            END IF
            CALL ztagfi(Ifltab, ifun, nrecs, IPnbin(JPnbin + KBtag + nbpwpa), &
                  IPnbin(JPnbin + KBhash + nbpwpa))
         END IF

         !     Should the status (% complete) be printed
         IF (LCatst) THEN
            n = mod(jnpath, 10)
            IF (n == 0) THEN
               ip = ((jnpath - 1) * 100) / nrecs
               WRITE(cpath(1:29), 99002) ip, jnpath
               CALL chrwt(MUnit, cpath(1:29) // char(13), 30)
            END IF
         END IF

         !     If this is a tag-hash code only call, bypass writing pathname
         IF (.NOT.Ltonly) THEN

            !     Is a short or extended version asked for
            IF (.NOT.Lextnd) THEN

               !     Get pathname and pathname length
               npath = IPnbin(JPnbin + KBnpat)
               CALL hol2ch(IPnbin(JPnbin + KBpath), cpath, nbmwpa)

               !     Pick up the number of data and header words,
               !     the data type, and the catalog tag identifier.
               nhead = IPnbin(JPnbin + KBnhea + nbpwpa)
               ndata = IPnbin(JPnbin + KBndat + nbpwpa)
               idtype = IPnbin(JPnbin + KBtype + nbpwpa)
               CALL holchr(IPnbin(JPnbin + KBtag + nbpwpa), 1, NTagc, cctag, 1)

               CALL zselca(cpath, npath, cctag(1:NTagc), ccprog, ccdate, cctime, cdtype, irvers, &
                     ndata, nhead, jnpath, Lselca, lmatch, Lcdcat, Lerr)
               IF (Lerr) GOTO 200

            ELSE

               !     Extended Catalog

               !     Get Information Block
               nadd = IPnbin(JPnbin + nbpwpa + KBainf)
               CALL zgtrec(Ifltab, INfo, NInfo + nbpwpa, nadd, .FALSE.)

               !     Extract information from this array
               irstat = INfo(KIstat)
               IF (irstat > 1) GOTO 150
               IF (INfo(KIflag)/=NPflag) GOTO 150
               !     Get pathname and pathname length
               npath = INfo(KInpat)
               CALL hol2ch(INfo(KIpath), cpath, nbmwpa)

               nhead = INfo(nbpwpa + KInuhe)
               ndata = INfo(nbpwpa + KIlnda)
               idtype = INfo(nbpwpa + KItype)
               irvers = INfo(nbpwpa + KIver)
               CALL holchr(INfo(nbpwpa + KIprog), 1, NProgc, ccprog, 1)
               CALL holchr(INfo(nbpwpa + KIdate), 1, NDatec, ccdate, 1)
               CALL holchr(INfo(nbpwpa + KItime), 1, NTimec, cctime, 1)
               CALL holchr(INfo(nbpwpa + KItag), 1, NTagc, cctag, 1)

               IF (idtype == 100) THEN
                  cdtype = "RTS"
               ELSE IF (idtype == 110) THEN
                  cdtype = "ITS"
               ELSE IF (idtype == 200) THEN
                  cdtype = "PD "
               ELSE IF (idtype == 300) THEN
                  cdtype = "TXT"
               ELSE
                  cdtype = "UND"
               END IF
               CALL zselca(cpath, npath, cctag(1:NTagc), ccprog, ccdate, cctime, cdtype, irvers, &
                     ndata, nhead, jnpath, Lselca, lmatch, Lcdcat, Lerr)
               IF (Lerr) GOTO 200

            END IF
         END IF

         !     Have we reached the number of records in the file?
         IF (jnpath >= nrecs) GOTO 200

      ELSE IF (IPnbin(JPnbin) == -1) THEN
         !     No more space in this block, read the next one
         EXIT Loop_1_1
      END IF

      !     Update the bin pointer (to next possible pathname location
      !     within this block).
      150 JPnbin = JPnbin + nbpwpa + NLbin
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
      !     Any more bins in the DSS file? (Exit to 800 if no more).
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
   200 IF (LCatst) THEN
      WRITE(cpath(1:29), 99002) 100, jnpath
      CALL chrwt(MUnit, cpath(1:29) // char(13), 30)
      !     CALL CHRWT (MUNIT, CHAR(10), 1)
      LCatst = .FALSE.
   END IF

   IF (MLevel >= 11) WRITE(MUnit, 99003)
   99003 FORMAT(t6, "-----DSS---Debug:  Exit  ZCATFI")
   RETURN
   99002 FORMAT(i3, "% Complete;", i7, " Records")

END SUBROUTINE zcatfi
