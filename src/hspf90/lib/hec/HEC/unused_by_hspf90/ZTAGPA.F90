SUBROUTINE ztagpa(Ifltab, Junit, Ctags, Ntags, Cpath, Npath, Nfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssbz_state
   USE hec_zdssnz_state
   USE hec_zdssiz_state
   USE hec_zdssts_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXTAGS = 50
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Junit
   CHARACTER(*), INTENT(IN), DIMENSION(*) :: Ctags
   INTEGER, INTENT(IN) :: Ntags
   CHARACTER(*), INTENT(OUT), DIMENSION(*) :: Cpath
   INTEGER, INTENT(OUT), DIMENSION(*) :: Npath
   INTEGER, INTENT(OUT) :: Nfound
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: cp
   CHARACTER(10) :: ct, ct2
   INTEGER :: i, ibpos, isize, jerr, jfound, jjbuff, jjrec, jtag, n, nbin, nbmwpa, nbnsiz, nbpwpa, &
         & nbwpat
   INTEGER(KIND=INT32) :: iadd
   INTEGER, DIMENSION(MXTAGS) :: ihcode
   EXTERNAL hol2ch, zabort, zerror, zgtrec
   !
   ! End of declarations
   !

   !     Given an array of tags (may be one tag), ZTAGPA finds
   !     the corresponding pathname(s).
   !     This routine quickly searches the DSS file for the pathnames
   !     (not the catalog file), and is the prefered means of
   !     obtaining pathnames from tags.
   !     If JUNIT is greater than zero, the pathnames are written to
   !     unit JUNIT (in a form readable by ZRDCAT) instead of being
   !     placed in array CPATH.
   !     NFOUND returns the number of pathnames found.
   !     NTAGS can be no more than 50.
   !     NPATH is an integer array that MUST be dimensioned to NTAGS
   !     (regardless if JUNIT is used).

   !     Written by Bill Charley at HEC, January 1990.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCM

   !ADD C.ZDSSBZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSTS

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit), Ntags, Ctags(1)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZTAGPA;  Unit:", i4, /, t11, "NTAGS:", i4, &
         &"   First Tag: -", a, "-")

   !     IF (IFLTAB(1).EQ.4) THEN
   !     WRITE (MUNIT, *)'ZTAGPA:  DSS file is not version 6!'
   !     NFOUND = 0
   !     RETURN
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZTAGPA", 0, Ifltab, " ", 0, " ", 0)

   !     Clear arrays
   jfound = 0
   Nfound = 0

   !     If we are writing pathname out to a file, clear that file
   IF (Junit > 0) THEN
      REWIND Junit
      WRITE(Junit, *, ERR=500, IOSTAT=jerr) " "
      REWIND Junit
   END IF

   IF (Ntags > MXTAGS) GOTO 400
   DO i = 1, Ntags
      Npath(i) = 0
      ihcode(i) = 0
   END DO
   jtag = NTag * NWpw

   !     Read the permanent section of the file
   iadd = 1
   CALL zgtrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .FALSE.)

   !     If the tag-hash code block exists, get it.
   IF (Ifltab(KTagbk) > 0) THEN

      CALL zgtrec(Ifltab, ilbuff, NTagbk, Ifltab(KTagbk), .FALSE.)
      ibpos = 3
      Loop_1_1: DO

         CALL hol2ch(ilbuff(ibpos), ct, jtag)

         DO i = 1, Ntags
            IF (ihcode(i) == 0) THEN
               ct2 = Ctags(i)
               IF (ct2(1:NTagc) == ct(1:NTagc)) THEN
                  ihcode(i) = ilbuff(ibpos + 2)
                  jfound = jfound + 1
                  IF (jfound == Ntags) EXIT Loop_1_1
               END IF
            END IF
         END DO

         ibpos = ibpos + 3

         IF (ibpos >= NTagbk - 2) THEN
            iadd = ilbuff(NTagbk)
            !     No more records left!
            IF (iadd <= 0) EXIT Loop_1_1
            !     Read next block
            CALL zgtrec(Ifltab, ilbuff, NTagbk, iadd, .FALSE.)
            ibpos = 3

         END IF
      END DO Loop_1_1

      !     ************************************************

      !     We have retrieved hash codes for the tags passed in.
      !     Get their pathnames

      IF (jfound > 0) THEN

         DO i = 1, Ntags

            IF ((ihcode(i) > 0) .AND. (Npath(i) == 0)) THEN
               IF (Ifltab(KTable) == 1) THEN
                  iadd = NPerm + ihcode(i)
                  CALL zgtrec(Ifltab, IPbadd, 1, iadd, .FALSE.)
                  !     Does a pathname bin exist for this hash code?  (Exit if no)
                  IF (IPbadd == 0) CYCLE

               ELSE IF (Ifltab(KTable) == 2) THEN
                  !     If no Hash table is used (type 2), read the bin directly
                  IPbadd = ((ihcode(i) - 1) * Ifltab(KBnsiz)) + Ifltab(KAfbin)

               ELSE
                  GOTO 300
               END IF

               !     Read the pathname bin
               5 isize = Ifltab(KBnsiz)
               CALL zgtrec(Ifltab, IPnbin, isize, IPbadd, .FALSE.)
               JPnbin = 1
               Loop_2_2: DO

                  !     Loop through the pathname bin, looking for this pathname
                  !     Any more pathnames left?
                  IF (IPnbin(JPnbin) == 0) EXIT Loop_2_2
                  nbwpat = ((IPnbin(JPnbin + KBnpat) - 1) / NCpw) + 1
                  IF (IPnbin(JPnbin) == 1) THEN
                     CALL hol2ch(IPnbin(JPnbin + nbwpat + KBtag), ct, jtag)

                     ct2 = Ctags(i)
                     IF (ct(1:NTagc) == ct2(1:NTagc)) THEN
                        !     Found it!
                        Npath(i) = IPnbin(JPnbin + KBnpat)
                        n = ((Npath(i) - 1) / NCmw) + 1
                        CALL hol2ch(IPnbin(JPnbin + KBpath), cp, n)
                        Nfound = Nfound + 1
                        IF (Junit > 0) THEN
                           WRITE(Junit, 99002) Nfound, ct(1:NTagc), cp(1:Npath(i))
                        ELSE
                           Cpath(i) = cp(1:Npath(i))
                        END IF
                        IF (Nfound/=Ntags) EXIT Loop_2_2
                        GOTO 200
                     END IF

                  ELSE IF (IPnbin(JPnbin) == -1) THEN
                     !     No more paths in this bin (bin full) - go to next path bin
                     n = Ifltab(KBnsiz) - 1
                     IPbadd = IPnbin(n)
                     GOTO 5
                  END IF
                  !     Check next path in block (unless no more)
                  JPnbin = JPnbin + nbwpat + NLbin
                  IF (JPnbin > (Ifltab(KBnsiz) - 2)) EXIT Loop_2_2
               END DO Loop_2_2

            END IF

         END DO

      END IF

   END IF

   !     ************************************************

   !     Some tags not in the tag-hash code table.
   !     Do a bute force search, looking for the other tags

   !     Get the first pathname bin address
   IF (Ifltab(KTable) == 1) THEN
      nbin = Ifltab(KBnblk)
   ELSE IF (Ifltab(KTable) == 2) THEN
      nbin = Ifltab(KHash)
   ELSE
      !     We should never get here
      GOTO 300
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
   Loop_1_3: DO WHILE (IPnbin(JPnbin)/=0)
      !     Yes - Compute the number of integer words in the pathname
      nbpwpa = ((IPnbin(JPnbin + KBnpat) - 1) / NCpw) + 1
      nbmwpa = ((IPnbin(JPnbin + KBnpat) - 1) / NCmw) + 1

      !     Record status good? (not deleted or renamed?)
      IF (IPnbin(JPnbin) == 1) THEN

         !     Yes.
         CALL hol2ch(IPnbin(JPnbin + KBtag + nbpwpa), ct, jtag)

         DO i = 1, Ntags
            IF (Npath(i) == 0) THEN
               ct2 = Ctags(i)
               IF (ct(1:NTagc) == ct2(1:NTagc)) THEN
                  !     Found it!
                  Npath(i) = IPnbin(JPnbin + KBnpat)
                  n = ((Npath(i) - 1) / NCmw) + 1
                  CALL hol2ch(IPnbin(JPnbin + KBpath), cp, n)
                  Nfound = Nfound + 1
                  IF (Junit > 0) THEN
                     WRITE(Junit, 99002) Nfound, ct(1:NTagc), cp(1:Npath(i))
                  ELSE
                     Cpath(i) = cp(1:Npath(i))
                  END IF
                  IF (Nfound == Ntags) GOTO 200
               END IF
            END IF
         END DO

      ELSE IF (IPnbin(JPnbin) == -1) THEN
         !     No more space in this block, read the next one
         EXIT Loop_1_3
      END IF

      !     Update the bin pointer (to next possible pathname location
      !     within this block).
      JPnbin = JPnbin + nbpwpa + NLbin
      !     Is that pointer too large?
      !     Go back and look for next pathnme within this bin
      IF (JPnbin > (Ifltab(KBnsiz) - 2)) EXIT Loop_1_3
   END DO Loop_1_3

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
   200 LSbuff(1) = .FALSE.
   IF (MLevel >= 11) WRITE(MUnit, 99003) Nfound
   99003 FORMAT(t6, "-----DSS---Debug:  Exit  ZTAGPA;  Numb Found:", i4)
   RETURN

   300 CALL zabort(Ifltab, 100, "ZTAGPA", 0, Ifltab(KTable), " ")

   400 WRITE(MUnit, 99004) Ntags, MXTAGS
   99004 FORMAT(/" -----DSS***  ZGETPA;  Error:  Too Many Tags Provided", " ***", /, &
         &" Number Given:", i5, ",   Maximum:", i5, /)
   GOTO 200

   500 IF (MLevel >= 1) WRITE(MUnit, 99005) Junit, jerr
   99005 FORMAT(/" -----DSS--- ZTAGPA:  Error during Write, Unit:", i4, /, " Error:", i5, /)
   GOTO 200
   99002 FORMAT(i6, 2X, a, 4X, a)

END SUBROUTINE ztagpa
