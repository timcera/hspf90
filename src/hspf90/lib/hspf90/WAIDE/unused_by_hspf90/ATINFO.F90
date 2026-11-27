!

SUBROUTINE wdsagn(Messfl, Saind, Sanam, Donfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(INOUT) :: Saind
   CHARACTER(1), INTENT(INOUT), DIMENSION(6) :: Sanam
   INTEGER, INTENT(INOUT) :: Donfg
   !
   ! Local variable declarations
   !
   INTEGER :: salen, satyp
   EXTERNAL wdsagx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine lists all the search attributes and gives details on
   !     attributes that are requested. (37=HELP, 38=DONE)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SAIND  - search attribute index number
   !     SANAM  - name of search attribute
   !     DONFG  - done flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL wdsagx(Messfl, Saind, Sanam, satyp, salen, Donfg)

END SUBROUTINE wdsagn


SUBROUTINE wdsafn(Messfl, Prtflg, Sanam, Saind)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(IN) :: Prtflg
   CHARACTER(1), DIMENSION(6) :: Sanam
   INTEGER, INTENT(INOUT) :: Saind
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   CHARACTER(1), SAVE :: comma
   INTEGER :: conflg, done, i, init, j, l, retcod, sclu, sgrp
   INTEGER, SAVE :: i0, i1, i6, i78
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(1), DIMENSION(6) :: safnam
   CHARACTER(1), DIMENSION(78) :: tbuff
   EXTERNAL chrchr, pmxcnw, wdsafi, zbldwr, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     determines if a user specified search attribute is valid, fills
   !     in missing characters in name

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     PRTFLG - flag requesting that attributes be printed
   !     SANAM  - name of search attribute
   !     SAIND  - index number of attribute or
   !              highest attribute number if printing

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk, comma, i0, i1, i6, i78/" ", ",", 0, 1, 6, 78/

   !     + + + END SPECIFICATIONS + + +

   sclu = 29

   IF (Prtflg/=0) THEN
      !       print valid attributes
      CALL zipc(i6, blnk, safnam)
      CALL zipc(i78, blnk, tbuff)
      i = 1
      Saind = 0
      init = 1
      Loop_1_1: DO
         Saind = Saind + 1
         CALL wdsafi(Messfl, safnam, Saind, Sanam, retcod)
         CALL chrchr(i6, Sanam, tbuff(i))
         i = i + lenstr(i6, Sanam)
         IF (retcod == -112) THEN
            !           more to come, add a comma
            tbuff(i) = comma
            i = 9 - mod(i, 8) + i
         END IF
         IF (i >= 70 .OR. retcod == -111) THEN
            i = i - 1
            CALL zbldwr(i, tbuff, init, -i1, l)
            init = 0
            CALL zipc(i78, blnk, tbuff)
            i = 1
         END IF
         IF (retcod/=-112) THEN
            !       keep screen for user to view
            CALL zbldwr(i0, blnk, init, i0, l)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
      !       check given name
   ELSE IF (lenstr(i6, Sanam) == 0) THEN
      !         user responded with blanks- done
      Saind = 38
   ELSE
      !         name is not all blanks, what is it?
      CALL chrchr(i6, Sanam, safnam)
      !         initialize output buffer
      CALL zipc(i78, blnk, tbuff)
      init = 1
      Saind = 1
      done = 0
      conflg = 1
      Loop_1_3: DO
         CALL wdsafi(Messfl, safnam, Saind, Sanam, retcod)
         IF (retcod == 0) THEN
            !             unique name found
            done = 1
         ELSE IF (retcod == -112) THEN
            !             multiple names match, put this one in the buffer
            l = lenstr(i6, Sanam)
            CALL chrchr(l, Sanam, tbuff(conflg))
            tbuff(conflg + l) = comma
            conflg = conflg + 8
            IF (conflg > 70) THEN
               !               output line of conflicting values
               IF (init == 1) THEN
                  !                 need header first time thru
                  sgrp = 20
                  CALL pmxcnw(Messfl, sclu, sgrp, i1, init, -i1, j)
                  init = 0
               END IF
               CALL zbldwr(conflg, tbuff, init, -i1, l)
               CALL zipc(i78, blnk, tbuff)
               conflg = 1
            END IF
         ELSE
            !             other retcod
            done = 1
         END IF
         IF (done/=0) THEN

            IF (conflg > 1 .OR. init == 0) THEN
               !           had some conflicts, check for final conflicting name
               l = lenstr(i6, Sanam)
               IF (retcod == 0 .AND. l > 0) THEN
                  !             last one found, clean return code, put in buffer
                  CALL chrchr(l, Sanam, tbuff(conflg))
                  conflg = conflg + l
               END IF
               IF (conflg > 1) THEN
                  !             had conflicts, flush rest of buffer and keep screen
                  IF (init == 1) THEN
                     sgrp = 20
                     CALL pmxcnw(Messfl, sclu, sgrp, i1, init, -i1, j)
                     init = 0
                  END IF
                  Loop_2_2: DO
                     !             remove trailing comma
                     conflg = conflg - 1
                     IF (tbuff(conflg)/=blnk(1) .AND. tbuff(conflg)/=comma) THEN
                        CALL zbldwr(conflg, tbuff, init, -i1, j)
                        Saind = 0
                        EXIT Loop_2_2
                     END IF
                  END DO Loop_2_2
               ELSE IF (init == 0) THEN
                  !             had conflicts, hold screen for user to view
                  CALL zbldwr(i0, blnk, init, -i1, j)
                  Saind = 0
               END IF
            END IF
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3
   END IF

END SUBROUTINE wdsafn


SUBROUTINE wdsagx(Messfl, Saind, Sanam, Satyp, Salen, Donfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MLEN = 224
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(INOUT) :: Saind
   CHARACTER(1), DIMENSION(6) :: Sanam
   INTEGER :: Satyp
   INTEGER :: Salen
   INTEGER, INTENT(OUT) :: Donfg
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(6) :: att
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   INTEGER :: cont, dpos, dptr, drec, flg, glen, hlen, i, ia, ib, ic, ilen, j, j1, j2, k, numl, &
         & sahlen, sahtyp, saindx, sclu, sgrp, tlen
   INTEGER, SAVE :: i0, i1
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(1), DIMENSION(90) :: mbuff
   REAL, DIMENSION(2) :: rtmp
   CHARACTER(1), DIMENSION(MLEN) :: tbuff
   EXTERNAL chrchr, chrdel, gettxt, intchr, pmxcnw, pmxtxr, prntxt, qtstr, wadgds, wadghl, wadgra, &
         & wadgva, wdbsgx, wdsafn, wdsagy, wmsgte, zbldwr, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine lists all the search attributes and more details on
   !     attributes that are requested. (37=HELP, 38=DONE, 39=ALL)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SAIND  - search attribute index number
   !     SANAM  - name of search attribute
   !     SATYP  - type of attribute
   !     SALEN  - length of attribute
   !     DONFG  - done flag

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk, i0, i1/" ", 0, 1/

   !     + + + END SPECIFICATIONS + + +

   sclu = 29
   Donfg = 0

   !       which attribute?
   100 i = 6
   CALL zipc(i, blnk, Sanam)
   sgrp = 1
   CALL qtstr(Messfl, sclu, sgrp, i, Sanam)
   IF (lenstr(i, Sanam) > 0) THEN
      !         attribute entered, get index, type, length
      CALL wdbsgx(Messfl, Sanam, Saind, Satyp, Salen)
   ELSE
      !         blank, all done
      Saind = 38
   END IF

   IF (Saind == 38) THEN
      !         user is done specifying attributes
      Donfg = 1

   ELSE IF (Saind == 0) THEN
      !         user specified a bad attribute
      sgrp = 2
      CALL prntxt(Messfl, sclu, sgrp)

   ELSE IF (Saind == 37) THEN
      !         need help
      !         fill TBUFF with text from message file
      numl = 90
      sgrp = 3
      CALL gettxt(Messfl, sclu, sgrp, numl, mbuff)
      numl = 78

      flg = 0
      Loop_1_2: DO
         !           which search attribute for details? (or done)
         sgrp = 4
         i = 6
         CALL zipc(i, blnk, att)
         CALL qtstr(Messfl, sclu, sgrp, i, att)
         CALL wdsafn(Messfl, i0, att, saindx)

         IF (saindx == 0) THEN
            !             attribute doesn't exist, try again
            sgrp = 2
            CALL pmxcnw(Messfl, sclu, sgrp, i1, -i1, i0, i)
         ELSE IF (saindx == 38) THEN
            !             user is done with help
            flg = 1
         ELSE
            !             good attribute, find record and print help info
            IF (saindx == 39) THEN
               !               wants All attributes, cant do right now
               !PRH                J1 = 1
               !PRH                J2 = NA
               sgrp = 6
               CALL prntxt(Messfl, sclu, sgrp)
            ELSE
               !               wants specific attribute
               j1 = saindx
               j2 = saindx
            END IF

            DO j = j1, j2
               IF (j < 37 .OR. j > 39) THEN
                  !                 do unless users responce was (ALL,DONE or HELP)
                  !                 write out name and description
                  CALL zipc(numl, blnk, tbuff)
                  ilen = 30
                  CALL chrchr(ilen, mbuff, tbuff)
                  CALL wdsagy(Messfl, j, tbuff(20), dptr, sahtyp, sahlen, i, k)
                  !                 move over comma after name
                  DO i = 25, 21, -1
                     IF (tbuff(i) == blnk(1)) CALL chrdel(numl, i, tbuff)
                  END DO
                  !                 fill in index number
                  i = 3
                  CALL intchr(j, i, i1, ia, tbuff(15))
                  !                 fill in description
                  CALL wadgds(Messfl, dptr, tbuff(30))
                  IF (ia < i) THEN
                     !                   move left rest of message
                     ic = i - ia
                     i = 15 + ia
                     DO ib = 1, ic
                        CALL chrdel(numl, i, tbuff)
                     END DO
                  END IF
                  CALL zbldwr(numl, tbuff, i1, -i1, i)
                  !                 write out type and length
                  ilen = 30
                  CALL chrchr(ilen, mbuff(61), tbuff)
                  i = (sahtyp + 2) * 10 + 1
                  ia = 10
                  CALL chrchr(ia, mbuff(i), tbuff(23))
                  i = 2
                  CALL intchr(sahlen, i, i1, ia, tbuff(11))
                  !                 type 1 is I, pos 31, etc
                  ilen = 31
                  IF (ia < i) THEN
                     !                   move left rest of message
                     ic = i - ia
                     i = 11 + ia
                     DO ib = 1, ic
                        CALL chrdel(ilen, i, tbuff)
                     END DO
                  END IF
                  CALL zbldwr(i1, blnk, i0, -i1, i)
                  CALL zbldwr(ilen, tbuff, i0, -i1, i)
                  !                 get help info, if available
                  CALL wadghl(Messfl, dptr, tlen, drec, dpos)
                  IF (tlen > 0) THEN
                     !                   help available, print it out
                     glen = 0
                     hlen = 0
                     Loop_3_1: DO
                        !                     write text lines until cont is 0
                        i = 78
                        CALL wmsgte(Messfl, tlen, i, drec, dpos, glen, hlen, ilen, tbuff, cont)
                        CALL zbldwr(ilen, tbuff, i0, -i1, i)
                        IF (cont/=1) EXIT Loop_3_1
                     END DO Loop_3_1
                  END IF
                  IF (sahtyp <= 2) THEN
                     !                   print min and max allowed values for numeric values
                     CALL wadgra(Messfl, dptr, sahtyp, rtmp(1), rtmp(2))
                     i = 3
                     ia = 2
                     CALL pmxtxr(Messfl, i1, i, i1, -i1, -i1, ia, rtmp)
                  ELSE
                     !                   print additional information about character vars
                     CALL wadgva(Messfl, dptr, MLEN, tlen, tbuff)
                     IF (tlen == 0) THEN
                        !                     any string allowed
                        sgrp = 5
                        CALL pmxcnw(Messfl, sclu, sgrp, i1, -i1, -i1, i)
                        !                     print valid strings
                     END IF
                  END IF
                  !                 wait for user
                  CALL zbldwr(i1, blnk, i0, i0, i)
               END IF
            END DO
         END IF
         IF (flg/=0) EXIT Loop_1_2
      END DO Loop_1_2
   END IF
   !       repeat request if user specified help or had bad entry
   IF (Saind == 37 .OR. Saind == 0) GOTO 100

END SUBROUTINE wdsagx


SUBROUTINE wdsalv(Messfl, Wdmsfl, Drec, Saind, Tbuff, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   INTEGER :: Drec
   INTEGER, INTENT(IN) :: Saind
   CHARACTER(1), DIMENSION(78) :: Tbuff
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(100) :: bbuff
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   CHARACTER(1), SAVE :: colon
   INTEGER, SAVE :: dec, i0, i11, i6, lenb, lrec, lwdm, sig
   INTEGER :: doit, dsaind, i, ip, itmp, j, jlen, k, k1, k2, l, len, lsaind, psaval, psind, salen, &
         & satyp
   CHARACTER(1), DIMENSION(53), SAVE :: errtxt
   INTEGER, EXTERNAL :: lenstr, wdgivl
   INTEGER, SAVE :: psa, samax
   REAL :: rtmp
   CHARACTER(1), DIMENSION(6) :: sanam
   CHARACTER(4), EXTERNAL :: wdgcvl
   REAL, EXTERNAL :: wdgrvl
   EXTERNAL chrchr, cvarar, decchx, intchr, wdsagy, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Given a WDM file, label record, and search attribute index,
   !     put the attribute name and value into a text buffer for output
   !     by the calling routine.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     WDMSFL - WDM file unit number
   !     DREC   - data set label record number
   !     SAIND  - index number of search attribute to list
   !     TBUFF  - output text string containing attribute name and value
   !     RETCOD - return code

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA colon, blnk, sig, dec, lenb, i0, i6, i11, lwdm, lrec/":", " ", 5, 3, 78, 0, 6, 11, 0, 0/
   DATA errtxt/"A", "t", "t", "r", "i", "b", "u", "t", "e", " ", "i", "n", "d", "e", "x", " ", &
         & "n", "u", "m", "b", "e", "r", " ", " ", " ", " ", " ", "n", "o", "t", " ", "f", "o", "u"&
         , &
         &"n", "d", " ", "o", "n", " ", "m", "e", "s", "s", "a", "g", "e", " ", "f", "i", "l", "e",&
         &"."/

   !     + + + END SPECIFICATIONS + + +

   !     init output buffer
   CALL zipc(lenb, blnk, Tbuff)
   Retcod = 0

   IF (Wdmsfl/=lwdm .OR. Drec/=lrec .OR. Saind < 0) THEN
      !       new or updated data-set label, get pointers
      ip = 10
      psa = wdgivl(Wdmsfl, Drec, ip)
      samax = wdgivl(Wdmsfl, Drec, psa)
      lwdm = Wdmsfl
      lrec = Drec
   END IF

   IF (samax > 0) THEN
      !       attributes exist on data set
      lsaind = abs(Saind)
      doit = 0
      i = 0
      Loop_1_1: DO
         !         look through available attributes for match
         i = i + 1
         psind = psa + i * 2
         dsaind = wdgivl(Wdmsfl, Drec, psind)
         !           attribute indices match
         IF (dsaind == lsaind) doit = 1
         IF (doit == 1) THEN
            !           output attribute value
            !           where do values start
            psaval = wdgivl(Wdmsfl, Drec, psind + 1)
            !           get details
            CALL wdsagy(Messfl, dsaind, sanam, j, satyp, salen, j, j)
            IF (lenstr(i6, sanam) == 0) THEN
               !             attribute not found on message file
               j = 3
               CALL intchr(dsaind, j, i0, k, errtxt(24))
               j = 53
               CALL chrchr(j, errtxt, Tbuff)
               !             list attribute
            ELSE IF (satyp <= 2) THEN
               !               integer or decimal type
               DO j = 1, salen, 6
                  k1 = psaval + j - 1
                  k2 = j + 5
                  IF (k2 > salen) k2 = salen
                  k2 = k1 - 1 + k2
                  CALL zipc(lenb, blnk, Tbuff)
                  IF (j == 1) THEN
                     !                   first of 6 (or less) of this attribute
                     CALL chrchr(i6, sanam, Tbuff(3))
                     Tbuff(10) = colon
                  END IF
                  l = 12
                  DO k = k1, k2
                     IF (satyp == 1) THEN
                        !                     integer attribute
                        itmp = wdgivl(Wdmsfl, Drec, k)
                        CALL intchr(itmp, i11, i0, jlen, Tbuff(l))
                     ELSE
                        !                     real attribute
                        rtmp = wdgrvl(Wdmsfl, Drec, k)
                        CALL decchx(rtmp, i11, sig, dec, Tbuff(l))
                     END IF
                     l = l + i11
                  END DO
               END DO
            ELSE
               !               character type
               j = psaval + (salen / 4) - 1
               CALL zipc(lenb, blnk, Tbuff)
               CALL chrchr(i6, sanam, Tbuff(3))
               Tbuff(10) = colon
               ip = 1
               DO k = psaval, j
                  bbuff(ip:ip + 3) = wdgcvl(Wdmsfl, Drec, k)
                  ip = ip + 4
               END DO
               len = (j - psaval + 1) * 4
               IF (len > 60) THEN
                  !                 too long for buffer
                  l = 60
               ELSE
                  l = len
               END IF
               CALL cvarar(len, bbuff, l, Tbuff(19))
            END IF
         END IF
         IF (doit/=0 .OR. i >= samax) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !       attribute not found on data set
   IF (doit == 0) Retcod = -1

END SUBROUTINE wdsalv
