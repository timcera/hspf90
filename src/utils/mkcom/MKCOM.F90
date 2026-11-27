!

! Code converted using TO_F90 by Alan Miller
! Date: 2025-08-10  Time: 02:06:05

PROGRAM mkcom

   !     + + + PURPOSE + + +
   !     make a common block from a data structure

   !     + + + PARAMETERS + + +
   INTEGER :: mxvar, mxsect, mxhead, mxequ, mxspa, mxdum, mxparm
   PARAMETER(mxvar=2000, mxsect=15, mxhead=20, mxequ=500, &
         mxspa=500, mxdum=50, mxparm=20)

   !     + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, k, l, ipos, ilen, tpos, lincnt, blklen, ibck, i1, i0, i6, &
         i12, i16, spafg, ldim(4), inpfl, outfl, secfl, spafl, spefl, &
         nfl, specvl(5), secsfl, dumdim(4), dumflg, dumsiz(mxdum), &
         dumcur, sizrem, siztot, sizstr, sizcur, siznow, lastvr, &
         lastsz, varcnt, vardim(4, mxvar), varuse(mxvar, mxsect), &
         equcnt, equdim(4, mxequ), equuse(mxequ, mxsect), heacnt, &
         heasec(mxhead), spacnt, spadim(4, mxspa), seccnt, spaptr, &
         secsiz(mxsect), secskp(mxsect, mxsect), dumcnt, equptr, &
         varadd(mxvar), equadd(mxequ), spadd(mxspa), parcnt, &
         parval(mxparm), parfil(mxparm), parfct, parwri, pardec, &
         paruse(mxparm, mxsect), parfus(mxparm, mxsect), addfl, ierror, echofl, varsiz, endadd
   CHARACTER(LEN=1) :: vartyp(mxvar), varcod(mxvar), equtyp(mxequ), cr
   CHARACTER(LEN=4) :: varsub(4, mxvar), equsub(4, mxequ), spasub(4, mxspa), &
         partag(mxparm)
   CHARACTER(LEN=6) :: varnam(mxvar), vardep(mxvar), comnam, modnam, &
         equnam(mxequ), dumnam(mxdum), spanam(mxspa), parnam(mxparm)
   CHARACTER(LEN=12) :: fname, secnam(mxsect), parfnm(mxparm)
   CHARACTER(LEN=16) :: varaso(mxvar), equaso(mxequ)
   CHARACTER(LEN=24) :: tmpnam, blknam
   CHARACTER(LEN=75) :: header(mxhead)
   CHARACTER(LEN=80) :: buff, obuff

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(header, headr1), (comnam, comnm1), (buff, buf1), &
         (tmpnam, tmpnm1), (varnam, varnm1), (dumnam, dumnm1), &
         (obuff, obuf1), (equnam, equnm1), (equaso, equas1), &
         (blknam, blknm1), (partag, partg1), (parnam, parnm1), (parfnm, parfn1)
   CHARACTER(LEN=1) :: headr1(75, mxhead), comnm1(6), buf1(80), &
         tmpnm1(24), varnm1(6, mxvar), dumnm1(6, mxdum), &
         obuf1(80), equnm1(6, mxequ), equas1(16, mxequ), &
         blknm1(24), partg1(4, mxparm), parnm1(6, mxparm), parfn1(12, mxparm)

   !     + + + FUNCTIONS + + +
   INTEGER :: lenstr

   !     + + + EXTERNALS + + +
   EXTERNAL lenstr, adtobf, getdim, varsze, dclvar, copyc, intchr, zipi

   !     + + + INPUT FORMATS + + +
   1000 FORMAT(a80)
   1010 FORMAT(a6, 4A4, 2(1X, a1), 1X, a16, 1X, a6, 1X, 20I1)
   1012 FORMAT(a6, 4A4, 1X, a1, 3X, a16, 8X, 20I1)
   1015 FORMAT(a6, 4A4)
   1020 FORMAT(2I10)
   1025 FORMAT(5X, a6, a4, i10, i4)
   1028 FORMAT(5X, a12)
   1030 FORMAT(i2)
   1040 FORMAT(i2, 1X, 20I1)
   1050 FORMAT(i1)

   !     + + + OUTPUT FORMATS + + +
   2000 FORMAT("C     from ", a12)
   2010 FORMAT("C     ", 75A1)
   2020 FORMAT("C     start byte: ", i6, " word:", i5)
   2090 FORMAT("C     end byte: ", i6, " word:", i5)
   2200 FORMAT(1X, a6, ":", a16, 1X, i5, 1X, a6, 2A4)
   2300 FORMAT(a6, 3I4, 1X, i5, " ")
   2350 FORMAT(a6, 4I4, 2I10)
   2400 FORMAT(80A1)
   2500 FORMAT(1X, a6, 5I5)
   2520 FORMAT(a12, 2I5)

   !     + + + END SPECIFICATIONS + + +

   !     ILEN= 80
   !     BUFF= 'C:\lib3.0\MkCom\PERLND\v12.3'
   !     CALL PXFCHDIR (BUFF,ILEN,IERROR)
   inpfl = 10
   OPEN(UNIT = inpfl, FILE="MKCOM.INP", STATUS="OLD")
   outfl = 11
   OPEN(UNIT = outfl, FILE="MKCOM.OUT")
   spafl = 12
   OPEN(UNIT = spafl, FILE="MKCOM.SPA")
   spefl = 13
   OPEN(UNIT = spefl, FILE="MKCOM.SPE")
   secfl = 14
   secsfl = 15
   OPEN(UNIT = secsfl, FILE="MKCOM.SEC")
   nfl = 16
   OPEN(UNIT = nfl, FILE="MKCOM.N")
   addfl = 17
   OPEN(UNIT = addfl, FILE="MKCOM.ADD")
   echofl = 18
   OPEN(UNIT = echofl, FILE="MKCOM.ECHO")

   i0 = 0
   i1 = 1
   i6 = 6
   i12 = 12
   i16 = 16
   cr = "R"

   varcnt = 0
   equcnt = 0
   spacnt = 0
   parcnt = 0
   parfct = 0
   heacnt = 0
   seccnt = 0
   !     default common name
   comnam = "SCRTCH"
   !     default module name
   modnam = " "
   !     default dummy dimensions
   dumdim(1) = 0
   dumdim(2) = 0
   dumdim(3) = 0
   !     nothing known about special actions
   specvl(1) = 0
   specvl(2) = 0
   specvl(3) = 0
   specvl(4) = 0
   specvl(5) = 0
   !     no parameters or parm files used
   DO i = 1, mxparm
      DO j = 1, mxsect
         paruse(i, j) = 0
         parfus(i, j) = 0
      END DO
   END DO

   30 CONTINUE
   READ(inpfl, 1000, END=200) buff
   WRITE(echofl, 1000) buff
   IF (buff(1:2) == "VA") THEN
      !         variable
      varcnt = varcnt + 1
      READ(buff(4:4), 1050) spafg
      READ(buff(6:80), 1010) varnam(varcnt), (varsub(i, varcnt), i = 1, 4), &
            vartyp(varcnt), varcod(varcnt), &
            varaso(varcnt), vardep(varcnt), &
            (varuse(varcnt, j), j = 1, mxsect)

      IF (vartyp(varcnt) == "D") THEN
         !           check to make sure begins on odd address
         i = mod(sizcur, 2)
         IF (i == 0) THEN
            !             need to insert dummy
            WRITE(*, *) "Need dummy before double-precision ", varnam(varcnt)
            STOP
         END IF
      END IF
      varadd(varcnt) = sizcur
      equptr = sizcur
      spaptr = sizcur
      CALL getdim(parcnt, partg1, varsub(1, varcnt), vardim(1, varcnt))
      CALL usepar(vardim(1, varcnt), mxvar, mxsect, varuse, varcnt, &
            mxparm, parcnt, parfil, paruse, parfus)
      IF (varuse(varcnt, seccnt) /= 2) THEN
         !           calc how much space for this variable
         CALL varsze(vardim(1, varcnt), vartyp(varcnt), parcnt, parval, siznow)
         !           increment total size
         sizcur = sizcur + siznow
      END IF

      IF (varnam(varcnt) == "SPACFL") THEN
         specvl(1) = varadd(varcnt)
      ELSE IF (varnam(varcnt) == "SPAFP ") THEN
         specvl(2) = varadd(varcnt)
      ELSE IF (varnam(varcnt) == "SPAKND") THEN
         specvl(3) = varadd(varcnt)
      ELSE IF (varnam(varcnt) == "SPOUT ") THEN
         specvl(4) = varadd(varcnt)
      ELSE IF (varnam(varcnt) == "SPNUND") THEN
         specvl(5) = varadd(varcnt)
      END IF

      IF (varcod(varcnt) == "T") THEN
         !           flag pointer loc needed for timser sections
         WRITE(outfl, 2200) modnam, varaso(varcnt), &
               varadd(varcnt), vardep(varcnt), varsub(1, varcnt), varsub(2, varcnt)
      END IF

      varsiz = 1
      DO i = 1, 4
         IF (vardim(i, varcnt) > 1) THEN
            varsiz = varsiz * vardim(i, varcnt)
         ELSE IF (vardim(i, varcnt) < 0) THEN
            varsiz = varsiz * parval(-vardim(i, varcnt))
         END IF
      END DO
      IF (vartyp(varcn) == "D") THEN
         varsiz = varsiz + 2
      END IF
      endadd = varadd(varcnt) + varsiz - 1
      WRITE(addfl, 2350) varnam(varcnt), (vardim(j, varcnt), j = 1, 4), &
            varadd(varcnt), endadd

      IF ((spafg == 1) .OR. (spafg == 3)) THEN
         !           info for special actions
         DO i = 1, 4
            IF (vardim(i, varcnt) < 0) THEN
               !               use parameter value
               ldim(i) = parval(-vardim(i, varcnt))
            ELSE
               !               use value
               ldim(i) = vardim(i, varcnt)
            END IF
         END DO
         IF (vartyp(varcnt) == "D") THEN
            !             double precision - make first subscript negative
            IF (vardim(1, varcnt) == 0) THEN
               !               no subscript - make minus one
               ldim(1) = -1
            ELSE
               !               negate value
               ldim(1) = -ldim(1)
            END IF
         END IF
         WRITE(obuff, 2300) varnam(varcnt), (ldim(i), i = 1, 3), varadd(varcnt)
         IF (obuff(9:10) == " 0") THEN
            !             no subscripts
            obuff(7:18) = " "
         ELSE IF (obuff(13:14) == " 0") THEN
            !             no second to fourth subscripts
            obuff(11:18) = " "
         ELSE IF (obuff(17:18) == " 0") THEN
            !             no third or fourth subscripts
            obuff(15:18) = " "
         END IF
         !           note that fourth subscripts are not allowed for spac variables
         ilen = 80
         WRITE(spafl, 2400)(obuf1(k), k = 1, lenstr(ilen, obuf1))
      END IF
      IF (spafg >= 2) THEN
         !           write variable to number file
         WRITE(nfl, 2350) varnam(varcnt), varadd(varcnt)
      END IF

   ELSE IF (buff(1:2) == "EQ") THEN
      !         equivalence
      equcnt = equcnt + 1
      READ(buff(4:4), 1050) spafg
      READ(buff(6:80), 1012) equnam(equcnt), (equsub(i, equcnt), i = 1, 4), &
            equtyp(equcnt), equaso(equcnt), &
            (equuse(equcnt, j), j = 1, mxsect)

      IF (equtyp(equcnt) == "D") THEN
         !           check to make sure begins on odd address
         i = mod(sizcur, 2)
         IF (i == 0) THEN
            !             need to insert dummy
            WRITE(*, *) "Need dummy before double-precision ", equnam(equcnt)
            STOP
         END IF
      END IF
      equadd(equcnt) = equptr
      CALL getdim(parcnt, partg1, equsub(1, equcnt), equdim(1, equcnt))
      CALL usepar(equdim(1, equcnt), mxequ, mxsect, equuse, equcnt, &
            mxparm, parcnt, parfil, paruse, parfus)
      CALL varsze(equdim(1, equcnt), equtyp(equcnt), parcnt, parval, siznow)
      equptr = equptr + siznow
      IF ((spafg == 1) .OR. (spafg == 3)) THEN
         !           info for special actions
         DO i = 1, 3
            IF (equdim(i, equcnt) < 0) THEN
               !               use parameter value
               ldim(i) = parval(-equdim(i, equcnt))
            ELSE
               !               use value
               ldim(i) = equdim(i, equcnt)
            END IF
         END DO
         IF (equtyp(equcnt) == "D") THEN
            !             double precision - make first subscript negative
            IF (equdim(1, equcnt) == 0) THEN
               !               no subscript - make minus one
               ldim(1) = -1
            ELSE
               !               negate value
               ldim(1) = -ldim(1)
            END IF
         END IF
         WRITE(obuff, 2300) equnam(equcnt), (ldim(i), i = 1, 3), equadd(equcnt)
         IF (obuff(9:10) == " 0") THEN
            !             no subscripts
            obuff(7:18) = " "
         ELSE IF (obuff(13:14) == " 0") THEN
            !             no second and third subscripts
            obuff(11:18) = " "
         ELSE IF (obuff(17:18) == " 0") THEN
            !             no third subscripts
            obuff(15:18) = " "
         END IF
         !           note that fourth subscripts are not allowed for spac variables
         ilen = 80
         WRITE(spafl, 2400)(obuf1(k), k = 1, lenstr(ilen, obuf1))
      END IF

   ELSE IF ((buff(1:2) == "SP") .OR. &
            (buff(1:2) == "AL")) THEN
      !         special action name or alias
      spacnt = spacnt + 1
      READ(buff(4:4), 1050) spafg
      READ(buff(6:23), 1015) spanam(spacnt), (spasub(i, spacnt), i = 1, 4)

      spadd(spacnt) = spaptr
      CALL getdim(parcnt, partg1, spasub(1, spacnt), spadim(1, spacnt))
      !         special action names don't use parameters, so skip usepar
      IF (buff(1:2) == "SP") THEN
         !           all except aliases must update memory location
         CALL varsze(spadim(1, spacnt), cr, parcnt, parval, siznow)
         spaptr = spaptr + siznow
      END IF
      IF ((spafg == 1) .OR. (spafg == 3)) THEN
         !           info for special actions
         WRITE(obuff, 2300) spanam(spacnt), (spadim(i, spacnt), i = 1, 3), spadd(spacnt)
         IF (obuff(9:10) == " 0") THEN
            !             no subscripts
            obuff(7:18) = " "
         ELSE IF (obuff(13:14) == " 0") THEN
            !             no second and third subscripts
            obuff(11:18) = " "
         ELSE IF (obuff(17:18) == " 0") THEN
            !             no third subscripts
            obuff(15:18) = " "
         END IF
         !           fourth subscripts are not allowed for spac variables
         ilen = 80
         WRITE(spafl, 2400)(obuf1(k), k = 1, lenstr(ilen, obuf1))
      END IF

   ELSE IF (buff(1:2) == "SI") THEN
      !         size
      READ(buff(6:25), 1020) siztot, sizstr
      sizcur = sizstr + 1

   ELSE IF (buff(1:2) == "MO") THEN
      !         module name
      modnam = buff(6:11)

   ELSE IF (buff(1:2) == "PM") THEN
      !         parameter definition
      parcnt = parcnt + 1
      READ(buff, 1025) parnam(parcnt), partag(parcnt), parval(parcnt), parfil(parcnt)

   ELSE IF (buff(1:2) == "PF") THEN
      !         parameter file definition
      parfct = parfct + 1
      READ(buff, 1028) parfnm(parfct)

   ELSE IF (buff(1:2) == "HE") THEN
      !         header
      heacnt = heacnt + 1
      READ(buff(3:4), 1030) heasec(heacnt)
      header(heacnt) = buff(6:80)

   ELSE IF (buff(1:2) == "CO") THEN
      !         common block name
      comnam = buff(6:11)

   ELSE IF (buff(1:2) == "SE") THEN
      !         output file names
      IF (seccnt > 0) THEN
         !           save size of last section
         secsiz(seccnt) = sizcur
      END IF
      seccnt = seccnt + 1
      secnam(seccnt) = buff(6:17)
      READ(buff(18:40), 1040) i, (secskp(j, seccnt), j = 1, mxsect)
      IF (i > 0) THEN
         !           reset where we are in common for this section to start
         sizcur = secsiz(i)
      END IF

   ELSE IF (buff(1:2) == "WR") THEN
      !         write (and restart), save size of last section
      secsiz(seccnt) = sizcur
      !         loop thru sections
      DO i = 1, seccnt
         !           determine size of osv for each section
         j = ((secsiz(i) - 1) / 500) + 1
         WRITE(secsfl, 2520) secnam(i), secsiz(i), j
         !           open output file for this section
         fname = secnam(i)
         OPEN(UNIT = secfl, FILE=fname)
         !           echo name
         WRITE(secfl, 2000) fname

         !           headers
         DO j = 1, heacnt
            IF (heasec(j) == 0 .OR. heasec(j) == i) THEN
               !               write this header
               l = 75
               WRITE(secfl, 2010)(headr1(k, j), k = 1, lenstr(l, headr1(1, j)))
            END IF
         END DO

         IF (sizstr > 0) THEN
            !             indicate not starting at 0
            WRITE(secfl, 2020) sizstr * 4, sizstr
         END IF

         IF (parcnt >= 1) THEN
            !             write parameters

            parwri = 0
            pardec = 0
            DO j = 1, parcnt
               IF (paruse(j, i) == 1) THEN
                  parwri = 1
                  IF (parfil(j) == 0) THEN
                     pardec = 1
                  END IF
               END IF
            END DO

            IF (parwri == 1) THEN
               !               header
               buff = "C"
               WRITE(secfl, 2400) buf1(1)
               buff = "C     + + + PARAMETERS + + +"
               WRITE(secfl, 2400)(buf1(k), k = 1, 28)

               !               declare parameters

               !               first declare any files used
               DO j = 1, parfct
                  IF (parfus(j, i) == 1) THEN
                     buff = "      INCLUDE "
                     ipos = 15
                     buf1(ipos) = ''''
                     ipos = ipos + 1
                     ilen = lenstr(i12, parfn1(1, j))
                     CALL copyc(ilen, parfn1(1, j), buf1(ipos))
                     buf1(ipos + ilen) = ''''
                     WRITE(secfl, 2400)(buf1(k), k = 1, ipos + ilen)
                  END IF
               END DO
               IF (pardec == 1) THEN
                  buff = "      INTEGER "
                  ipos = 18
                  blknam(1:ipos) = buff(1:ipos)
                  blklen = ipos
                  lincnt = 0
                  DO j = 1, parcnt
                     IF ((paruse(j, i) == 1) .AND. (parfil(j) == 0)) THEN
                        ilen = lenstr(i6, parnm1(1, j))
                        tpos = 1
                        CALL copyc(ilen, parnm1(1, j), tmpnm1(tpos))
                        tpos = tpos + ilen
                        tmpnm1(tpos) = ","
                        IF (ipos + tpos > 70) THEN
                           !                       wont fit on this line
                           lincnt = lincnt + 1
                           IF (lincnt > 10) THEN
                              !                         no trailing comma
                              ibck = 2
                           ELSE
                              !                         need trailing comma
                              ibck = 1
                           END IF
                           WRITE(secfl, 2400)(buf1(ilen), ilen = 1, ipos - ibck)
                           !                       reinit line
                           IF (lincnt > 10) THEN
                              !                         new parameter header
                              buff(1:20) = blknam(1:20)
                              lincnt = 1
                           ELSE
                              buff = " "
                              buff(6:6) = "$"
                           END IF
                           ipos = 18
                        END IF
                        buff(ipos:ipos + tpos) = tmpnam(1:tpos)
                        ipos = ipos + tpos
                     END IF
                  END DO
                  !                 clear out final buffer
                  WRITE(secfl, 2400)(buf1(k), k = 1, ipos - 2)

                  !                 parameter statements
                  DO j = 1, parcnt
                     IF ((paruse(j, i) == 1) .AND. (parfil(j) == 0)) THEN
                        buff = "      PARAMETER ("
                        ipos = 18
                        ilen = lenstr(i6, parnm1(1, j))
                        CALL copyc(ilen, parnm1(1, j), buf1(ipos))
                        ipos = ipos + ilen
                        buff(ipos:ipos + 2) = " = "
                        ipos = ipos + 3
                        CALL intchr(parval(j), i6, i1, ilen, buf1(ipos))
                        ipos = ipos + ilen
                        buf1(ipos) = ")"
                        ipos = ipos + 1
                        WRITE(secfl, 2400)(buf1(k), k = 1, ipos)
                     END IF
                  END DO
               END IF

               !               footer
               buff = "C"
               WRITE(secfl, 2400) buf1(1)
            END IF
         END IF

         !           all variables in common
         buff = "      COMMON/"
         ipos = 14
         ilen = lenstr(i6, comnm1)
         CALL copyc(ilen, comnm1, buf1(ipos))
         ipos = ipos + ilen
         buf1(ipos) = "/"
         blknam(1:ipos) = buff(1:ipos)
         blklen = ipos
         lincnt = 0
         ipos = ipos + 1
         dumflg = 0
         dumcur = 0
         dumcnt = 0
         DO j = 1, varcnt
            IF (varuse(j, i) == 1) THEN
               IF (dumflg > 0) THEN
                  !                 clear out this dummy
                  dumcnt = dumcnt + 1
                  tmpnam = "DUM"
                  CALL intchr(dumcnt, i6, i1, l, tmpnm1(4))
                  dumnam(dumcnt) = tmpnam(1:l + 3)
                  dumsiz(dumcnt) = dumcur
                  dumcur = 0
                  dumflg = 0
                  CALL adtobf(dumnm1(1, dumcnt), dumdim, secfl, i0, &
                        blknam, blklen, parcnt, parnam, ipos, buf1, buff, lincnt)
                  buf1(ipos) = ","
                  ipos = ipos + 1
               END IF
               !               in use
               CALL adtobf(varnm1(1, j), dumdim, secfl, i0, &
                     blknam, blklen, parcnt, parnam, ipos, buf1, buff, lincnt)
               buf1(ipos) = ","
               ipos = ipos + 1
            ELSE IF (varuse(j, i) /= 2) THEN
               !               not in use, not sure about skip, need to skip?
               k = 0
               !               used in prev sections?
               100 CONTINUE
               k = k + 1
               IF (varuse(j, k) == 0 .AND. k < i) GOTO 100

               IF (secskp(k, i) /= 1) THEN
                  !                 not skipping, increment current dummy var
                  CALL varsze(vardim(1, j), vartyp(j), parcnt, parval, siznow)
                  !                 increment current dummy size
                  dumcur = dumcur + siznow
                  dumflg = 1
               END IF
            END IF
         END DO

         !           dummy variable to ending position

         !           find last variable used
         lastvr = varcnt + 1
         120 CONTINUE
         lastvr = lastvr - 1
         IF (varuse(lastvr, i) /= 1) GOTO 120

         !           find address of end of last variable
         CALL varsze(vardim(1, lastvr), vartyp(lastvr), parcnt, parval, lastsz)

         !           calculate size remaining
         sizrem = siztot - varadd(lastvr) - lastsz + 1
         IF (sizrem > 0) THEN
            !             a dummy must be added
            dumcnt = dumcnt + 1
            dumnam(dumcnt) = "DUM" // modnam(1:3)
            dumsiz(dumcnt) = sizrem
            CALL adtobf(dumnm1(1, dumcnt), dumdim, secfl, i1, &
                  blknam, blklen, parcnt, parnam, ipos, buf1, buff, lincnt)
         END IF
         !           declare variables
         CALL dclvar(secfl, varcnt, vartyp, varnm1, vardim, varuse(1, i), parcnt, parnam)

         IF (dumcnt > 0) THEN
            !             declare dummys
            buff = "      INTEGER"
            blknam(1:20) = buff(1:20)
            blklen = 20
            lincnt = 1
            ipos = 21
            DO j = 1, dumcnt
               IF (dumsiz(j) > 1) THEN
                  !                 a dummy array
                  dumdim(1) = dumsiz(j)
               END IF
               CALL adtobf(dumnm1(1, j), dumdim, secfl, i0, &
                     blknam, blklen, parcnt, parnam, ipos, buf1, buff, lincnt)
               !               assume not an array
               dumdim(1) = 0
               buf1(ipos) = ","
               ipos = ipos + 1
            END DO
            !             clear out final buffer
            WRITE(secfl, 2400)(buf1(k), k = 1, ipos - 2)
         END IF

         IF (equcnt > 0) THEN
            !             equivalence
            buff = "C"
            WRITE(secfl, 2400) buf1(1)
            buff = "      EQUIVALENCE "
            blknam(1:20) = buff(1:20)
            blklen = 20
            lincnt = 1
            ipos = 21
            DO j = 1, equcnt
               IF (equuse(j, i) == 1) THEN
                  tmpnm1(1) = "("
                  ilen = lenstr(i6, equnm1(1, j))
                  tpos = 2
                  CALL copyc(ilen, equnm1(1, j), tmpnm1(tpos))
                  tpos = tpos + ilen
                  tmpnm1(tpos) = ","
                  tpos = tpos + 1
                  ilen = lenstr(i16, equas1(1, j))
                  CALL copyc(ilen, equas1(1, j), tmpnm1(tpos))
                  tpos = tpos + ilen
                  tmpnm1(tpos) = ")"
                  IF (ipos + tpos > 70) THEN
                     !                   wont fit on this line
                     lincnt = lincnt + 1
                     IF (lincnt > 10) THEN
                        !                     no trailing comma
                        ibck = 2
                     ELSE
                        !                     need trailing comma
                        ibck = 1
                     END IF
                     WRITE(secfl, 2400)(buf1(ilen), ilen = 1, ipos - ibck)
                     !                   reinit line
                     IF (lincnt > 10) THEN
                        !                     new equiv
                        buff(1:20) = blknam(1:20)
                        lincnt = 1
                     ELSE
                        buff = " "
                        buff(6:6) = "$"
                     END IF
                     ipos = 21
                  END IF
                  buff(ipos:ipos + tpos) = tmpnam(1:tpos)
                  ipos = ipos + tpos
                  buff(ipos:ipos) = ","
                  ipos = ipos + 1
               END IF
            END DO
            !             clear out final buffer
            WRITE(secfl, 2400)(buf1(k), k = 1, ipos - 2)
            !             declare equival vars
            CALL dclvar(secfl, equcnt, equtyp, equnm1, equdim, &
                  equuse(1, i), parcnt, parnam)
         END IF
         !           end
         WRITE(secfl, 2090) siztot * 4, siztot
         !           done this section
         CLOSE(UNIT = secfl)
      END DO
      !         blank lines to other output file
      WRITE(outfl, *)
      WRITE(spafl, *)
      !         reset counters
      varcnt = 0
      equcnt = 0
      spacnt = 0
      heacnt = 0
      seccnt = 0
      parcnt = 0
      parfct = 0
      !         reset parameter usage
      k = mxsect * mxparm
      CALL zipi(k, i0, paruse)
      CALL zipi(k, i0, parfus)
      IF (modnam /= " ") THEN
         !           whats known about special actions for this operating module
         WRITE(spefl, 2500) modnam, specvl
      END IF
      !         nothing known about special actions for next
      specvl(1) = 0
      specvl(2) = 0
      specvl(3) = 0
      specvl(4) = 0
      specvl(5) = 0
      !         reset default module name
      modnam = " "
   END IF
   GOTO 30

   200 CONTINUE

END PROGRAM mkcom


SUBROUTINE adtobf(var, dim, ofl, iwrt, blknam, blklen, parcnt, parnam, &
      ipos, buf1, buff, lincnt)

   !     + + + PURPOSE + + +
   !     add a variable to output buffer, write buffer if needed

   !     + + + DUMMY ARGUMENTS + + +
   CHARACTER(LEN=1) :: var(6)
   INTEGER :: dim(4)
   INTEGER :: ofl
   INTEGER :: iwrt
   CHARACTER(LEN=24) :: blknam
   INTEGER :: blklen
   INTEGER :: parcnt
   CHARACTER(LEN=6) :: parnam(parcnt)
   INTEGER :: ipos
   CHARACTER(LEN=1) :: buf1(80)
   CHARACTER(LEN=80) :: buff
   INTEGER :: lincnt

   !     + + + ARGUMENT DEFINITIONS + + +
   !     VAR    - variable name
   !     DIM    - variable dimensions
   !     OFL    - output file
   !     IWRT   - force write flag
   !     IPOS   - position in output file
   !     BUF1   - output buffer as single chars
   !     BUFF   - output buffer as long string

   !     + + + PARAMETERS + + +
   INTEGER :: mxlin
   PARAMETER(mxlin=18)

   !     + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, tlen, i6, i1, ibck
   CHARACTER(LEN=1) :: tmpnm1(35)

   !     + + + FUNCTIONS + + +
   INTEGER :: lenstr

   !     + + + EXTERNALS + + +
   EXTERNAL lenstr, copyc, intchr

   !     + + + DATA INITIALIZATIONS + + +
   DATA i1, i6/1, 6/

   !     + + + OUTPUT FORMATS + + +
   2000 FORMAT(80A1)

   !     + + + END SPECIFICATIONS + + +

   ilen = lenstr(i6, var)
   CALL copyc(ilen, var, tmpnm1)
   tlen = ilen
   IF (dim(1) /= 0) THEN
      !       have a first dim
      tlen = tlen + 1
      tmpnm1(tlen) = "("
      IF (dim(1) > 0) THEN
         !         constant subscript
         CALL intchr(dim(1), i6, i1, ilen, tmpnm1(tlen + 1))
      ELSE
         !         parameter subscript
         CALL cvarar(i6, parnam(-dim(1)), i6, tmpnm1(tlen + 1))
         ilen = lenstr(i6, tmpnm1(tlen + 1))
      END IF
      tlen = tlen + ilen
      IF (dim(2) /= 0) THEN
         !         second dim also
         tlen = tlen + 1
         tmpnm1(tlen) = ","
         IF (dim(2) > 0) THEN
            !           constant subscript
            CALL intchr(dim(2), i6, i1, ilen, tmpnm1(tlen + 1))
         ELSE
            !           parameter subscript
            CALL cvarar(i6, parnam(-dim(2)), i6, tmpnm1(tlen + 1))
            ilen = lenstr(i6, tmpnm1(tlen + 1))
         END IF
         tlen = tlen + ilen
         IF (dim(3) /= 0) THEN
            !           third dim also
            tlen = tlen + 1
            tmpnm1(tlen) = ","
            IF (dim(3) > 0) THEN
               !             constant subscript
               CALL intchr(dim(3), i6, i1, ilen, tmpnm1(tlen + 1))
            ELSE
               !             parameter subscript
               CALL cvarar(i6, parnam(-dim(3)), i6, tmpnm1(tlen + 1))
               ilen = lenstr(i6, tmpnm1(tlen + 1))
            END IF
            tlen = tlen + ilen
            IF (dim(4) /= 0) THEN
               !             fourth dim also
               tlen = tlen + 1
               tmpnm1(tlen) = ","
               IF (dim(4) > 0) THEN
                  !               constant subscript
                  CALL intchr(dim(4), i6, i1, ilen, tmpnm1(tlen + 1))
               ELSE
                  !               parameter subscript
                  CALL cvarar(i6, parnam(-dim(4)), i6, tmpnm1(tlen + 1))
                  ilen = lenstr(i6, tmpnm1(tlen + 1))
               END IF
               tlen = tlen + ilen
            END IF
         END IF
      END IF
      tlen = tlen + 1
      tmpnm1(tlen) = ")"
   END IF

   IF (ipos + tlen > 70) THEN
      !       wont fit on this line
      lincnt = lincnt + 1
      IF (lincnt > mxlin) THEN
         !         no trailing comma
         ibck = 2
      ELSE
         !         leave trailing comma
         ibck = 1
      END IF
      WRITE(ofl, 2000)(buf1(ilen), ilen = 1, ipos - ibck)
      !       reinit line
      IF (lincnt > mxlin) THEN
         !         new header
         buff(1:blklen) = blknam(1:blklen)
         lincnt = 1
         ipos = blklen + 1
      ELSE
         !         continuation
         buff = " "
         buff(6:6) = "$"
         ipos = 21
      END IF
   END IF

   CALL copyc(tlen, tmpnm1, buf1(ipos))
   ipos = ipos + tlen

   IF (iwrt == 1) THEN
      !       force write
      WRITE(ofl, 2000)(buf1(ilen), ilen = 1, ipos - 1)
      buff = " "
      ipos = 1
   END IF

   RETURN
END SUBROUTINE adtobf


SUBROUTINE getdim(parcnt, partg1, vsub, &
      vdim)

   !     + + + PURPOSE + + +
   !     parse character subscripts and set use flags for parms and parm files

   !     + + + DUMMY ARGUMENTS + + +
   INTEGER :: parcnt
   CHARACTER(LEN=1) :: partg1(4, parcnt)
   CHARACTER(LEN=4) :: vsub(4)
   INTEGER :: vdim(4)

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PARCNT - number of parameters defined
   !     PARTG1 - parameter subscript tags
   !     VSUB   - character value of variable subscripts
   !     VDIM   - dimensions of variable

   !     + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4, par
   CHARACTER(LEN=1) :: buff1(4)

   !     + + + FUNCTIONS + + +
   INTEGER :: chkstr

   !     + + + EXTERNALS + + +
   EXTERNAL chkstr

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(buff, buff1)
   CHARACTER(LEN=4) :: buff

   !     + + + OUTPUT FORMATS + + +
   1000 FORMAT(i4)

   !     + + + END SPECIFICATIONS + + +

   i4 = 4

   DO i = 1, 4
      READ(vsub(i), 1000, ERR=10) vdim(i)
      GOTO 20
      10 CONTINUE
      buff = vsub(i)
      par = chkstr(i4, parcnt, buff1, partg1)
      IF (par >= 1) THEN
         vdim(i) = -par
      ELSE
         STOP "BAD SUBSCRIPT VALUE OR PARAMETER SUBSTITUTION"
      END IF
      20 CONTINUE
   END DO

   RETURN
END SUBROUTINE getdim


SUBROUTINE usepar(vdim, mxvar, mxsect, varuse, varcnt, mxparm, &
      parcnt, parfil, paruse, parfus)

   !     + + + PURPOSE + + +
   !     parse character subscripts and set use flags for parms and parm files

   !     + + + DUMMY ARGUMENTS + + +
   INTEGER :: vdim(4), mxvar, mxsect, varuse(mxvar, mxsect), varcnt, &
         mxparm, parcnt, parfil(parcnt), paruse(mxparm, mxsect), parfus(mxparm, mxsect)

   !     + + + ARGUMENT DEFINITIONS + + +
   !     VDIM   - dimensions of variable, negative if parameter
   !     MXVAR  - maximum allowed variables
   !     MXSECT - maximum allowed sections
   !     VARUSE - flag indicating whether a variable is used in a given section
   !     VARCNT - number of variables defined
   !     MXPARM - maximum allowed parameters
   !     PARCNT - number of parameters defined
   !     PARFIL - file index for parameter include file
   !     PARUSE - flag indicating if parameter used this section
   !     PARFUS - flag indicating if parameter file used this section

   !     + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, par

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, 4
      IF (vdim(i) < 0) THEN
         !         variable uses a parameter
         par = -vdim(i)
         DO j = 1, mxsect
            IF (varuse(varcnt, j) >= 1) THEN
               paruse(par, j) = 1
               IF (parfil(par) >= 1) THEN
                  parfus(parfil(par), j) = 1
               END IF
            END IF
         END DO
      END IF
   END DO

   RETURN
END SUBROUTINE usepar


SUBROUTINE varsze(vdim, vtyp, parcnt, parval, &
      vsiz)

   !     + + + PURPOSE + + +
   !     calculate the amount of space needed by a variable

   !     + + + DUMMY ARGUMENTS + + +
   INTEGER :: vdim(4)
   CHARACTER(LEN=1) :: vtyp
   INTEGER :: parcnt
   INTEGER :: parval(parcnt)
   INTEGER :: vsiz

   !     + + + ARGUMENT DEFINITIONS + + +
   !     VDIM   - dimensions of variable
   !     VTYP   - type of variable
   !     PARCNT - number of declared parameters
   !     PARVAL - values of parameters
   !     VSIZ   - size of variable (words)

   !     + + + LOCAL VARIABLES + + +
   INTEGER :: i, ldim(4)

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, 4
      IF (vdim(i) >= 0) THEN
         ldim(i) = vdim(i)
      ELSE
         ldim(i) = parval(-vdim(i))
      END IF
   END DO

   IF (ldim(4) > 0) THEN
      !       4th var
      vsiz = ldim(1) * ldim(2) * ldim(3) * ldim(4)
   ELSE IF (ldim(3) > 0) THEN
      !       3d var
      vsiz = ldim(1) * ldim(2) * ldim(3)
   ELSE IF (ldim(2) > 0) THEN
      !       2d var
      vsiz = ldim(1) * ldim(2)
   ELSE IF (ldim(1) > 0) THEN
      !       1st var
      vsiz = ldim(1)
   ELSE
      !       scalar
      vsiz = 1
   END IF

   IF (vtyp == "D") THEN
      !       double prec, adjust size
      vsiz = vsiz * 2
   END IF

   RETURN
END SUBROUTINE varsze


SUBROUTINE dclvar(ofl, cnt, typ, nm1, dim, USE, parcnt, parnam)

   !     + + + PURPOSE + + +
   !     write out variable declarations

   !     + + + DUMMY VARIABLES + + +
   INTEGER :: ofl, cnt, dim(4, cnt), USE(cnt), parcnt
   CHARACTER(LEN=1) :: nm1(6, cnt), typ(cnt)
   CHARACTER(LEN=6) :: parnam(parcnt)

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OFL    - output file unit number
   !     CNT    - count of variables to write out
   !     TYP    - type of each variable
   !     NM1    - each variables name
   !     DIM    - each variables dimensions

   !     + + + LOCAL VARIABLES + + +
   INTEGER :: ipos, icnt, j, k, i0, lincnt, blklen
   CHARACTER(LEN=24) :: blknam
   CHARACTER(LEN=80) :: buff

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(buff, buf1)
   CHARACTER(LEN=1) :: buf1(80)

   !     + + + EXTERNALS + + +
   EXTERNAL adtobf

   !     + + + OUTPUT FORMATS + + +
   2400 FORMAT(80A1)

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   !     declare integers
   buff = "      INTEGER"
   blknam(1:20) = buff(1:20)
   blklen = 20
   lincnt = 1
   ipos = blklen + 1
   icnt = 0
   DO j = 1, cnt
      IF (typ(j) == "I" .AND. USE(j) == 1) THEN
         !         process me
         icnt = icnt + 1
         CALL adtobf(nm1(1, j), dim(1, j), ofl, i0, blknam, blklen, parcnt, parnam, &
               ipos, buf1, buff, lincnt)
         buf1(ipos) = ","
         ipos = ipos + 1
      END IF
   END DO
   IF (icnt > 0) THEN
      !       clear out final buffer
      WRITE(ofl, 2400)(buf1(k), k = 1, ipos - 2)
   END IF

   !     declare reals
   buff = "      REAL   "
   blknam(1:20) = buff(1:20)
   blklen = 20
   lincnt = 1
   ipos = blklen + 1
   icnt = 0
   DO j = 1, cnt
      IF (typ(j) == "R" .AND. USE(j) == 1) THEN
         !         process me
         icnt = icnt + 1
         CALL adtobf(nm1(1, j), dim(1, j), ofl, i0, blknam, blklen, parcnt, parnam, &
               ipos, buf1, buff, lincnt)
         buf1(ipos) = ","
         ipos = ipos + 1
      END IF
   END DO
   IF (icnt > 0) THEN
      !       clear out final buffer
      WRITE(ofl, 2400)(buf1(k), k = 1, ipos - 2)
   END IF

   !     declare doubles
   buff = "      DOUBLE PRECISION"
   blknam(1:23) = buff(1:23)
   blklen = 24
   lincnt = 1
   ipos = blklen + 1
   icnt = 0
   DO j = 1, cnt
      IF (typ(j) == "D" .AND. USE(j) == 1) THEN
         !         process me
         icnt = icnt + 1
         CALL adtobf(nm1(1, j), dim(1, j), ofl, i0, blknam, blklen, parcnt, parnam, &
               ipos, buf1, buff, lincnt)
         buf1(ipos) = ","
         ipos = ipos + 1
      END IF
   END DO
   IF (icnt > 0) THEN
      !       clear out final buffer
      WRITE(ofl, 2400)(buf1(k), k = 1, ipos - 2)
   END IF

   RETURN
END SUBROUTINE dclvar
