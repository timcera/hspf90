!

SUBROUTINE ssmodi(Messfl, Lsennm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), INTENT(IN) :: Lsennm
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(48) :: anawdm, implid, ival, perlid, rchrid, rchtmp
   CHARACTER(1) :: blnk
   CHARACTER(78) :: chead, ucinfo
   CHARACTER(1), DIMENSION(78) :: chead1
   REAL, EXTERNAL :: chrdec
   INTEGER, DIMENSION(3) :: clen
   INTEGER :: cnum, i, i0, i1, i20, i3, i4, i5, i78, i8, ilen, im1, inum, ipos, iret, j, k, mxrch, &
         & nimp, nland, nper, nrch, numnet, perfst, perlst, resp, rnum, sclu, sgrp, tlen
   CHARACTER(1), DIMENSION(5) :: ctemp
   CHARACTER(1), DIMENSION(128) :: ctxt
   INTEGER, DIMENSION(8, 3, 48) :: cval2
   INTEGER, DIMENSION(2, 3, 48) :: cval5
   INTEGER, DIMENSION(6) :: dates
   INTEGER, DIMENSION(5) :: evpdsn, pcpdsn
   CHARACTER(8), DIMENSION(5) :: evpnam, pcpnam
   CHARACTER(8) :: gloid, lcon, tmpnam
   REAL, DIMENSION(20, 48) :: impacr
   INTEGER, DIMENSION(12, 48) :: ival3
   INTEGER, DIMENSION(1, 48) :: ival4
   REAL, DIMENSION(50, 48) :: landac
   CHARACTER(1), DIMENSION(20) :: landu1
   CHARACTER(20), DIMENSION(48) :: landus
   CHARACTER(64) :: lsends
   INTEGER, DIMENSION(48, 3) :: metseg
   INTEGER, DIMENSION(12) :: noin
   REAL :: r0, rfact
   REAL, DIMENSION(48) :: rchini, rchlen, rchslo
   CHARACTER(8), DIMENSION(48) :: rchnam
   INTEGER, DIMENSION(336, 2) :: rchnet
   REAL, DIMENSION(13) :: rval
   REAL, DIMENSION(12, 48) :: rvaln, rvalsv
   CHARACTER(1), DIMENSION(8 * 48) :: strin1
   CHARACTER(1), DIMENSION(80, 48) :: tbuff
   EXTERNAL carvar, copyr, cvarar, decchx, gethsp, getmet, gstglv, pmxcnw, prntxt, puthsp, q1edit, &
         & q1init, qgetct, qgeti, qrescx, qresp, qsetct, qseti, ssmadd, ssmchr, ssmdel, tsdsma, &
         & tsdsmd, tsespc, zbldwr, zgtret, zipc, zipi, zipr, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify an existing scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     LSENNM - scenario name

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i1 = 1
   i0 = 0
   i3 = 3
   i4 = 4
   i5 = 5
   i8 = 8
   i20 = 20
   i78 = 78
   r0 = 0.0
   blnk = " "
   sclu = 62
   mxrch = 48

   !     let user know that processing is going on
   sgrp = 60
   CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, i)

   !     get all values from hspf data structure
   CALL gethsp(mxrch, dates, nrch, rchnam, ucinfo, rchlen, metseg, numnet, rchnet, landac, landus, &
         & anawdm, rchini, impacr, nimp, implid, rchrid, nper, perlid, rchslo)
   lsends = ucinfo
   DO i = 1, 48
      !       set temp array of reach wdm data set numbers
      rchtmp(i) = anawdm(i)
   END DO
   !     get evap and precip data set numbers and names
   CALL getmet(pcpnam, evpnam, pcpdsn, evpdsn)
   !     set global variable for valid reaches
   gloid = "RCHNAM  "
   ilen = 8 * nrch
   DO i = 1, nrch
      ipos = ((i - 1) * 8) + 1
      CALL cvarar(i8, rchnam(i), i8, strin1(ipos))
      ival(i) = 0
   END DO
   CALL gstglv(gloid, i8, ilen, strin1, nrch, ival)

   !       modify options loop
   100 sgrp = 40
   CALL qresp(Messfl, sclu, sgrp, resp)
   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         add a reach
      IF (nrch < mxrch) THEN
         !           room to add another
         CALL ssmadd(Messfl, sclu, mxrch, nimp, landus, rchtmp, pcpnam, evpnam, pcpdsn, evpdsn, &
               & metseg, rchlen, rchini, landac, impacr, rchnet, numnet, nrch, rchnam, rchrid, &
               & rchslo)
         !           set global variable for valid reaches
         gloid = "RCHNAM  "
         ilen = 8 * nrch
         DO i = 1, nrch
            ipos = ((i - 1) * 8) + 1
            CALL cvarar(i8, rchnam(i), i8, strin1(ipos))
            ival(i) = 0
         END DO
         CALL gstglv(gloid, i8, ilen, strin1, nrch, ival)
      ELSE
         !           tell user no more room left in reach array
         sgrp = 63
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (3)

      !         delete a reach, set valid responses
      IF (nrch > 0) THEN
         !           there are some valid reaches, okay to continue
         CALL ssmdel(Messfl, sclu, mxrch, rchtmp, anawdm, metseg, rchlen, rchini, landac, impacr, &
               & rchnet, numnet, nrch, rchnam, rchrid, rchslo)
         !           set global variable for valid reaches
         gloid = "RCHNAM  "
         ilen = 8 * nrch
         DO i = 1, nrch
            ipos = ((i - 1) * 8) + 1
            CALL cvarar(i8, rchnam(i), i8, strin1(ipos))
            ival(i) = 0
         END DO
         CALL gstglv(gloid, i8, ilen, strin1, nrch, ival)
      ELSE
         !           tell user no reaches available
         sgrp = 64
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (4)

      !         modify characteristics of a reach
      IF (nrch > 0) THEN
         !           there are some valid reaches, okay to continue
         CALL ssmchr(Messfl, sclu, mxrch, nimp, landus, rchtmp, pcpnam, evpnam, pcpdsn, evpdsn, &
               & metseg, rchlen, rchini, landac, impacr, rchnet, numnet, nrch, rchnam, rchslo)
      ELSE
         !           tell user no reaches available
         sgrp = 65
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (5)

      !         modify land surface table
      IF (nrch > 0) THEN
         !           there are some valid reaches, okay to continue
         sgrp = 45
         !           allow previous
         i = 4
         CALL zstcma(i, i1)
         !           fill in data values
         inum = 1
         rnum = 12
         cnum = 1
         i = 12 * mxrch
         CALL zipr(i, r0, rvaln)
         CALL zipi(i, i0, ival3)
         cval2(1, 1, 1) = 0
         i = 80 * mxrch
         CALL zipc(i, blnk, tbuff)
         !           build header string and put on screen
         chead = "                     Acres of each land use" // &
               &" type (up to 12)                   "
         CALL cvarar(i78, chead, i78, chead1)
         CALL zbldwr(i78, chead1, i1, im1, i)
         !           figure out how many land use types and build header
         CALL zipc(i78, blnk, chead1)
         chead1(3) = "R"
         chead1(4) = "e"
         chead1(5) = "a"
         chead1(6) = "c"
         chead1(7) = "h"
         ipos = 9
         nland = 0
         i = 12
         CALL zipi(i, i0, noin)
         DO i = 1, 48
            !             loop through each perlnd for land use types
            IF (landus(i)/="                    ") THEN
               !               name entered
               IF (i <= 1) THEN
                  !                 put name in header
                  CALL cvarar(i20, landus(i), i20, landu1)
                  ipos = ipos + 2
                  chead1(ipos) = landu1(1)
                  ipos = ipos + 1
                  chead1(ipos) = landu1(2)
                  ipos = ipos + 1
                  chead1(ipos) = landu1(3)
                  ipos = ipos + 1
                  chead1(ipos) = landu1(4)
                  !                 put data for this perlnd/reach into screen
                  nland = nland + 1
                  DO j = 1, nrch
                     rvaln(nland, j) = landac(i, j)
                  END DO
                  noin(1) = 1
                  !                 see if name same as previous name
               ELSE IF (landus(i)/=landus(i - 1)) THEN
                  !                   need to put this name in header
                  CALL cvarar(i20, landus(i), i20, landu1)
                  ipos = ipos + 2
                  chead1(ipos) = landu1(1)
                  ipos = ipos + 1
                  chead1(ipos) = landu1(2)
                  ipos = ipos + 1
                  chead1(ipos) = landu1(3)
                  ipos = ipos + 1
                  chead1(ipos) = landu1(4)
                  !                   put data for this perlnd/reach into screen
                  nland = nland + 1
                  DO j = 1, nrch
                     rvaln(nland, j) = landac(i, j)
                  END DO
                  !                   keep track of how many perlnds in each land use class
                  noin(ipos - 13 - ((nland - 1) * 4)) = 1
               ELSE
                  !                   already have name in header,
                  !                   put data for this perlnd/reach into screen
                  DO j = 1, nrch
                     rvaln(nland, j) = rvaln(nland, j) + landac(i, j)
                  END DO
                  !                   increment count of number of perlnds in this class
                  noin(ipos - 13 - ((nland - 1) * 4)) = noin(ipos - 13 - ((nland - 1) * 4)) + 1
               END IF
            END IF
         END DO
         !           put implnd name into header
         ipos = ipos + 2
         chead1(ipos) = "I"
         ipos = ipos + 1
         chead1(ipos) = "M"
         ipos = ipos + 1
         chead1(ipos) = "P"
         ipos = ipos + 1
         chead1(ipos) = " "
         !           put implnd data into buffer
         DO i = 1, 20
            DO j = 1, nrch
               rvaln(nland + 1, j) = impacr(i, j) + rvaln(nland + 1, j)
            END DO
         END DO
         CALL zbldwr(i78, chead1, i0, im1, i)
         CALL zmnsst
         DO i = 1, nrch
            !             fill in reaches in tbuff
            CALL cvarar(i8, rchnam(i), i8, tbuff(1, i))
         END DO
         !           need to make sure number fits in field
         DO i = 1, mxrch
            DO j = 1, 12
               IF (rvaln(j, i) > 999.0) THEN
                  !                 convert to char string
                  CALL decchx(rvaln(j, i), i5, i3, i0, ctemp)
                  !                 convert back to real
                  rvaln(j, i) = chrdec(i4, ctemp)
               END IF
            END DO
         END DO
         !           save values in table for later checking
         i = 12 * mxrch
         CALL copyr(i, rvaln, rvalsv)
         !           do land surface table
         CALL qrescx(Messfl, sclu, sgrp, inum, rnum, cnum, nrch, i1, ival3, rvaln, cval2, tbuff)
         CALL zgtret(iret)
         IF (iret/=2) THEN
            !             user wants to continue
            !             look through table values to see if any have changed
            DO i = 1, nrch
               perfst = 1
               DO j = 1, nland
                  IF ((abs(rvaln(j, i) - rvalsv(j, i)) > 0.999 .AND. rvaln(j, i) > 99.999) .OR. &
                        & (abs(rvaln(j, i) - rvalsv(j, i)) > 0.0999 .AND. rvaln(j, i) < 99.999)) &
                        THEN
                     !                   value has changed
                     !                   figure out which landac values reflect this one
                     perlst = perfst + noin(j) - 1
                     !                   sum of landac(i,perfst)..(i,perlst) must equal table val
                     IF (abs(rvalsv(j, i)) > 1.0E-5) THEN
                        !                     not a zero value to start
                        rfact = rvaln(j, i) / rvalsv(j, i)
                        !                     scale values of landac accordingly
                        DO k = perfst, perlst
                           landac(k, i) = landac(k, i) * rfact
                        END DO
                     ELSE
                        !                     came in with a zero,
                        !                     factor acreage equally over all perlnds for this lu
                        DO k = perfst, perlst
                           landac(k, i) = rvaln(j, i) / (perlst - perfst + 1)
                        END DO
                     END IF
                  END IF
                  !                 keep track of which perlnd for next time through
                  perfst = perfst + noin(j)
               END DO
            END DO
            !             check for changes in impervious areas
            DO i = 1, nrch
               j = nland + 1
               IF ((abs(rvaln(j, i) - rvalsv(j, i)) > 0.999 .AND. rvaln(j, i) > 99.999) .OR. &
                     & (abs(rvaln(j, i) - rvalsv(j, i)) > 0.0999 .AND. rvaln(j, i) < 99.999)) THEN
                  !                 value has changed
                  !                 figure out which impacr values reflect this one
                  !                 sum of impacr(i, ) must equal table val
                  IF (abs(rvalsv(j, i)) > 1.0E-5) THEN
                     !                   not a zero value to start
                     rfact = rvaln(j, i) / rvalsv(j, i)
                     !                   scale values of impacr accordingly
                     DO k = 1, nimp
                        impacr(k, i) = impacr(k, i) * rfact
                     END DO
                  ELSE
                     !                   came in with a zero,
                     !                   factor acreage equally over all implnds for this lu
                     DO k = 1, nimp
                        impacr(k, i) = rvaln(j, i) / (nimp)
                     END DO
                  END IF
               END IF
            END DO
         END IF
         !           turn previous off
         i = 4
         CALL zstcma(i, i0)
      ELSE
         !           tell user no reaches available
         sgrp = 66
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (6)

      !         modify upstream table
      IF (nrch > 0) THEN
         !           there are some valid reaches, okay to continue
         sgrp = 46
         !           allow previous
         i = 4
         CALL zstcma(i, i1)
         inum = 1
         rnum = 1
         cnum = 8
         ival(1) = 0
         rval(1) = 0
         i = 80 * mxrch
         CALL zipc(i, blnk, tbuff)
         DO i = 1, nrch
            !             fill in reaches in tbuff
            CALL cvarar(i8, rchnam(i), i8, tbuff(1, i))
            !             look through reach network array to see if any reaches
            !             are upstream of this one
            cval2(1, 1, i) = 0
            cval2(2, 1, i) = 0
            cval2(3, 1, i) = 0
            cval2(4, 1, i) = 0
            cval2(5, 1, i) = 0
            cval2(6, 1, i) = 0
            cval2(7, 1, i) = 0
            cval2(8, 1, i) = 0
            k = 1
            DO j = 1, numnet
               IF (rchnet(j, 2) == i) THEN
                  !                 found an upstream reach
                  k = k + 8
                  CALL cvarar(i8, rchnam(rchnet(j, 1)), i8, tbuff(k, i))
               END IF
            END DO
         END DO
         ival(1) = 0
         CALL qrescx(Messfl, sclu, sgrp, inum, rnum, cnum, nrch, i1, ival, rval, cval2, tbuff)
         CALL zgtret(iret)
         IF (iret/=2) THEN
            !             user wants to continue
            numnet = 0
            DO i = 1, nrch
               DO j = 9, 64, 8
                  CALL carvar(i8, tbuff(j, i), i8, tmpnam)
                  IF (tmpnam/=" ") THEN
                     !                   a connection was entered, is it valid
                     DO k = 1, nrch
                        IF (tmpnam == rchnam(k)) THEN
                           !                       valid connection
                           numnet = numnet + 1
                           rchnet(numnet, 1) = k
                           rchnet(numnet, 2) = i
                        END IF
                     END DO
                  END IF
               END DO
            END DO
         END IF
         !           turn previous off
         i = 4
         CALL zstcma(i, i0)
      ELSE
         !           tell user no reaches available
         sgrp = 67
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (7)

      !         modify downstream table
      IF (nrch > 0) THEN
         !           there are some valid reaches, okay to continue
         sgrp = 47
         !           allow previous
         i = 4
         CALL zstcma(i, i1)
         inum = 1
         rnum = 1
         cnum = 8
         ival(1) = 0
         rval(1) = 0
         i = 80 * mxrch
         CALL zipc(i, blnk, tbuff)
         DO i = 1, nrch
            !             fill in reaches in tbuff
            CALL cvarar(i8, rchnam(i), i8, tbuff(1, i))
            !             look through reach network array to see if any reaches
            !             are downstream of this one
            cval2(1, 1, i) = 0
            cval2(2, 1, i) = 0
            cval2(3, 1, i) = 0
            cval2(4, 1, i) = 0
            cval2(5, 1, i) = 0
            cval2(6, 1, i) = 0
            cval2(7, 1, i) = 0
            cval2(8, 1, i) = 0
            k = 1
            DO j = 1, numnet
               IF (rchnet(j, 1) == i) THEN
                  !                 found a downstream reach
                  k = k + 8
                  CALL cvarar(i8, rchnam(rchnet(j, 2)), i8, tbuff(k, i))
               END IF
            END DO
         END DO
         CALL qrescx(Messfl, sclu, sgrp, inum, rnum, cnum, nrch, i1, ival, rval, cval2, tbuff)
         CALL zgtret(iret)
         IF (iret/=2) THEN
            !             user wants to continue
            numnet = 0
            DO i = 1, nrch
               DO j = 9, 64, 8
                  CALL carvar(i8, tbuff(j, i), i8, tmpnam)
                  IF (tmpnam/=" ") THEN
                     !                   a connection was entered, is it valid
                     DO k = 1, nrch
                        IF (tmpnam == rchnam(k)) THEN
                           !                       valid connection
                           numnet = numnet + 1
                           rchnet(numnet, 2) = k
                           rchnet(numnet, 1) = i
                        END IF
                     END DO
                  END IF
               END DO
            END DO
         END IF
         !           turn previous off
         i = 4
         CALL zstcma(i, i0)
      ELSE
         !           tell user no reaches available
         sgrp = 68
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (8)

      !         modify analysis options table
      IF (nrch > 0) THEN
         !           there are some valid reaches, okay to continue
         sgrp = 48
         !           allow previous
         i = 4
         CALL zstcma(i, i1)
         inum = 1
         rnum = 1
         cnum = 2
         rval(1) = 0
         CALL zipi(6 * nrch, i0, cval5)
         CALL zipi(nrch, i0, ival4)
         DO i = 1, nrch
            !             set initial values for valids
            cval5(1, 1, i) = 1
            IF (rchtmp(i) == 0) THEN
               !               no analysis desired for this reach
               cval5(2, 1, i) = 1
            ELSE IF (rchtmp(i) > 0) THEN
               !               analysis desired for this reach
               cval5(2, 1, i) = 2
            END IF
         END DO
         i = 80 * mxrch
         CALL zipc(i, blnk, tbuff)
         DO i = 1, nrch
            !             fill in reaches in tbuff
            CALL cvarar(i8, rchnam(i), i8, tbuff(1, i))
         END DO
         CALL qrescx(Messfl, sclu, sgrp, inum, rnum, cnum, nrch, i1, ival4, rval, cval5, tbuff)
         CALL zgtret(iret)
         IF (iret/=2) THEN
            !             user wants to continue
            DO i = 1, nrch
               !               put new analysis flags back into array
               rchtmp(i) = cval5(2, 1, i) - 1
            END DO
         END IF
         !           turn previous off
         i = 4
         CALL zstcma(i, i0)
      ELSE
         !           tell user no reaches available
         sgrp = 69
         CALL prntxt(Messfl, sclu, sgrp)
      END IF

      !         done, return
      GOTO 200
   CASE (9)
      GOTO 200
   END SELECT

   !         modify general specs
   sgrp = 41
   CALL q1init(Messfl, sclu, sgrp)
   !         allow previous
   i = 4
   CALL zstcma(i, i1)

   !         fill in char fields for sen name and description
   cnum = 2
   clen(1) = 8
   clen(2) = 60
   tlen = 68
   CALL cvarar(clen(1), Lsennm, clen(1), ctxt)
   CALL cvarar(clen(2), lsends, clen(2), ctxt(9))
   CALL qsetct(cnum, clen, tlen, ctxt)

   !         fill in dates from default
   inum = 6
   CALL qseti(inum, dates)

   CALL q1edit(iret)
   IF (iret/=2) THEN
      !           user wants to continue
      CALL qgetct(cnum, clen, tlen, ctxt)
      CALL carvar(clen(2), ctxt(9), clen(2), lsends)
      CALL qgeti(inum, dates)
   END IF
   !         turn previous off
   i = 4
   CALL zstcma(i, i0)

   200 IF (resp <= 8) GOTO 100

   !     let user know that processing is going on
   sgrp = 59
   CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, i)

   !     check for need to create new data sets or delete old ones
   lcon = "FLOW    "
   DO i = 1, nrch
      !       set search criteria
      CALL tsespc(Lsennm, rchnam(i), lcon)
      IF (rchtmp(i) > 0) THEN
         !         mark for create if cant find match
         CALL tsdsma(i0, anawdm(i))
      ELSE IF (rchtmp(i) == 0 .AND. anawdm(i)/=0) THEN
         !         mark for delete if no longer need it
         CALL tsdsmd
         anawdm(i) = 0
      END IF
   END DO

   !     new routine here to put all values back into hspf data structure
   ucinfo = lsends
   CALL puthsp(mxrch, dates, nrch, rchnam, ucinfo, rchlen, metseg, numnet, rchnet, landac, anawdm, &
         & rchini, impacr, nimp, implid, rchrid, nper, perlid, rchslo)

END SUBROUTINE ssmodi


SUBROUTINE ssmadd(Messfl, Sclu, Smxrch, Nimp, Landus, Rchtmp, Pcpnam, Evpnam, Pcpdsn, Evpdsn, &
      & Metseg, Rchlen, Rchini, Landac, Impacr, Rchnet, Numnet, Nrch, Rchnam, Rchrid, &
      & Rchslo)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Smxrch
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Nimp
   CHARACTER(20), DIMENSION(Smxrch) :: Landus
   INTEGER, INTENT(OUT), DIMENSION(Smxrch) :: Rchtmp
   CHARACTER(8), DIMENSION(5) :: Pcpnam
   CHARACTER(8), DIMENSION(5) :: Evpnam
   INTEGER, INTENT(IN), DIMENSION(5) :: Pcpdsn
   INTEGER, INTENT(IN), DIMENSION(5) :: Evpdsn
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch, 3) :: Metseg
   REAL, INTENT(OUT), DIMENSION(Smxrch) :: Rchlen
   REAL, INTENT(OUT), DIMENSION(Smxrch) :: Rchini
   REAL, INTENT(OUT), DIMENSION(50, Smxrch) :: Landac
   REAL, INTENT(OUT), DIMENSION(20, Smxrch) :: Impacr
   INTEGER, INTENT(OUT), DIMENSION(7 * Smxrch, 2) :: Rchnet
   INTEGER, INTENT(INOUT) :: Numnet
   INTEGER, INTENT(INOUT) :: Nrch
   CHARACTER(8), INTENT(INOUT), DIMENSION(48) :: Rchnam
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Rchrid
   REAL, INTENT(OUT), DIMENSION(Smxrch) :: Rchslo
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: cbas, cnum, dnum, found, ftret, i, i0, i1, i20, i4, i78, i8, im1, inum, ipos, iret, &
         & j, k, nevp, nland, nmflds, npcp, opcnt, oplen, perfst, perlst, prevfg, rnum, sgrp, &
         & tlen
   CHARACTER(78) :: chead
   CHARACTER(1), DIMENSION(78) :: chead1
   INTEGER, DIMENSION(3) :: clen
   CHARACTER(8) :: cnone, tmpnam
   CHARACTER(1), DIMENSION(128) :: ctxt
   INTEGER, DIMENSION(4) :: cval1, opval
   INTEGER, DIMENSION(14) :: cval3, ival2
   INTEGER, DIMENSION(13, 3, 1) :: cvalx
   INTEGER, DIMENSION(7) :: downst, upst
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   REAL(KIND=REAL64), DIMENSION(1, 1) :: dvalx
   INTEGER, DIMENSION(1) :: ftunit
   INTEGER, DIMENSION(6) :: ival
   INTEGER, DIMENSION(1, 1) :: ivalx
   CHARACTER(1), DIMENSION(20) :: landu1
   INTEGER, DIMENSION(2) :: mnsel, mxsel
   INTEGER, DIMENSION(12) :: noin
   REAL :: r0
   REAL, DIMENSION(4) :: rdef, rmax, rmin
   REAL, DIMENSION(13) :: rval
   REAL, DIMENSION(5) :: rval5
   REAL, DIMENSION(12, 48) :: rvalsv
   REAL, DIMENSION(12, 1) :: rvalx
   CHARACTER(1), DIMENSION(150, 1) :: tbuffx
   CHARACTER(1), DIMENSION(960) :: urspst
   INTEGER, DIMENSION(288) :: vlinfg
   EXTERNAL carvar, copyr, cvarar, haddff, haddft, haddop, hdelft, prntxt, q1edit, q1init, qgetct, &
         & qgetf, qgetop, qgetr, qgtcob, qrescz, qscset, qsetct, qsetop, qsetr, qstcob, qupcas, &
         & zbldwr, zgtret, zipc, zipi, zipr, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a reach to an existing scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen message cluster
   !     SMXRCH - maximum number of reaches
   !     RCHTMP - array of reach data set numbers
   !     PCPNAM - precip station names
   !     EVPNAM - evap station names
   !     PCPDSN - precip data set numbers
   !     EVPDSN - evap data set numbers
   !     NUMNET - number of network connections
   !     NIMP   - number of impervious areas
   !     METSEG - associated met segment for each reach
   !     RCHNET - reach to reach source/target pairs
   !     RCHLEN - length of each reach
   !     LANDAC - acres flowing into each reach from each perlnd
   !     RCHINI - initial volume in each reach
   !     IMPACR - number of acres from each implnd to each reach
   !     LANDUS - array of land use types for each perlnd
   !     NRCH   - number of reaches in this scenario
   !     RCHNAM - array of names of each reach
   !     RCHRID - array of reach ids
   !     RCHSLO - slope of reach

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   im1 = -1
   r0 = 0.0
   i1 = 1
   i4 = 4
   i20 = 20
   i8 = 8
   i78 = 78
   blnk = " "

   !     initialize fields for first screen
   opval(1) = 4
   opval(2) = 0
   opval(3) = 0
   !     set initial defaults
   rnum = 4
   CALL zipr(rnum, r0, rval)
   rval(2) = 0.01
   Rchnam(Nrch + 1) = "NEWRCH"
   Loop_1_2: DO
      ival(1) = 0
      rmin(1) = 0.0
      rmin(2) = 0.01
      rmin(3) = 0.0
      rmin(4) = 0.0
      rmax(1) = -999
      rmax(2) = -999
      rmax(3) = -999
      rmax(4) = -999
      rdef(1) = 0.0
      rdef(2) = 0.01
      rdef(3) = 0.0
      rdef(4) = 0.0
      dval(1) = 0.0
      cval1(1) = 1
      cval1(2) = 1
      cval1(3) = 1
      cval1(4) = 1
      ival2(1) = 8
      ival2(2) = 8
      ival2(3) = 0
      ival2(4) = 0
      ival2(5) = 0
      ival2(6) = 0
      ival2(7) = 0
      ival2(8) = 0
      ival2(9) = 0
      ival2(10) = 0
      ival2(11) = 0
      ival2(12) = 8
      ival2(13) = 0
      ival2(14) = 8

      !       set invalid values to choose for reach names
      DO i = 1, Nrch
         !         fill in each valid reach name
         CALL cvarar(i8, Rchnam(i), i8, urspst(((i - 1) * 8) + 1))
         CALL cvarar(i8, Rchnam(i), i8, urspst(((i - 1) * 8) + 1 + (Nrch * 8)))
      END DO

      !       set valid prcp station names
      npcp = 0
      DO i = 1, 5
         !         count how many pcp stations
         !           valid met station, count it
         IF (Pcpnam(i)/=" ") npcp = npcp + 1
      END DO
      IF (npcp > 0) THEN
         !         some station names exist
         cnone = "NONE    "
         CALL cvarar(i8, cnone, i8, urspst((2 * 8 * Nrch) + 1))
         DO i = 1, npcp
            !           fill in each valid met station name
            CALL cvarar(i8, Pcpnam(i), i8, urspst(((i - 1) * 8) + 9 + (2 * 8 * Nrch)))
         END DO
      END IF

      !       set valid evap station names
      nevp = 0
      DO i = 1, 5
         !         count how many evp stations
         !           valid evp station, count it
         IF (Evpnam(i)/=" ") nevp = nevp + 1
      END DO
      IF (nevp > 0) THEN
         !         some station names exist
         cnone = "NONE    "
         CALL cvarar(i8, cnone, i8, urspst((9 + (8 * npcp) + (2 * 8 * Nrch))))
         DO i = 1, nevp
            !           fill in each valid evp station name
            CALL cvarar(i8, Evpnam(i), i8, urspst((i * 8) + 9 + (8 * npcp) + (2 * 8 * Nrch)))
         END DO
      END IF

      !       set valid responses
      cval3(1) = Nrch
      cval3(2) = Nrch
      cval3(3) = 0
      cval3(4) = 0
      cval3(5) = 0
      cval3(6) = 0
      cval3(7) = 0
      cval3(8) = 0
      cval3(9) = 0
      cval3(10) = 0
      cval3(11) = 0
      cval3(12) = npcp + 1
      cval3(13) = 0
      cval3(14) = nevp + 1
      i = 4
      nmflds = 14
      CALL zipi(nmflds, i0, vlinfg)
      vlinfg(2) = 1
      vlinfg(12) = 1
      vlinfg(14) = 1
      !       clear out existing valids
      vlinfg(1) = 0
      CALL qscset(i1, i4, i1, i, nmflds, ival, ival, ival, rmin, rmax, rdef, dval, dval, dval, &
            & vlinfg, cval3, cval1, ival2, urspst)
      vlinfg(1) = 2
      CALL qscset(i1, i4, i1, i, nmflds, ival, ival, ival, rmin, rmax, rdef, dval, dval, dval, &
            & vlinfg, cval3, cval1, ival2, urspst)

      sgrp = 42
      CALL q1init(Messfl, Sclu, sgrp)

      !       set reach name, met name
      cnum = 2
      clen(1) = 8
      clen(2) = 8
      clen(3) = 8
      tlen = 16
      CALL cvarar(clen(1), Rchnam(Nrch + 1), clen(1), ctxt)
      CALL cvarar(clen(2), Rchnam(1), clen(2), ctxt(9))
      CALL qsetct(cnum, clen, tlen, ctxt)
      cnum = 3
      cbas = 3
      CALL qstcob(cnum, cbas, cval1)

      !       set reach characteristics
      rnum = 4
      CALL qsetr(rnum, rval)

      !       set ftable options
      opcnt = 2
      oplen = 3
      mxsel(1) = 1
      mnsel(1) = 1
      mxsel(2) = 2
      mnsel(2) = 0
      CALL qsetop(opcnt, oplen, mxsel, mnsel, opval)

      !       allow previous
      i = 4
      CALL zstcma(i, i1)
      prevfg = 0
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         user wants to continue
         Nrch = Nrch + 1
         cnum = 1
         CALL qgetct(cnum, clen, tlen, ctxt)
         CALL qupcas(clen(1), ctxt(1))
         CALL carvar(clen(1), ctxt, clen(1), Rchnam(Nrch))

         !         get associated met segment
         cnum = 4
         cbas = 2
         CALL qgtcob(cnum, cbas, cval1)
         !         see which options on
         CALL qgetop(oplen, opval)

         !         get associated pcp segment
         IF (cval1(2) == 1) THEN
            !           no associated segment
            Metseg(Nrch, 1) = 0
         ELSE
            !           have an associated segment
            Metseg(Nrch, 1) = Pcpdsn(cval1(2) - 1)
         END IF
         !         get associated evp segment
         IF (cval1(3) == 1) THEN
            !           no associated segment
            Metseg(Nrch, 2) = 0
         ELSE
            !           have an associated segment
            Metseg(Nrch, 2) = Evpdsn(cval1(3) - 1)
         END IF
         Metseg(Nrch, 3) = -99
         !           prcp segment has been specified and wanted
         IF (Metseg(Nrch, 1) > 0 .AND. opval(2) == 1) Metseg(Nrch, 3) = 1
         IF (Metseg(Nrch, 2) > 0) THEN
            !           evap segment has been specified
            IF (opval(2) == 2 .OR. opval(3) == 2) THEN
               !             evap wanted
               IF (Metseg(Nrch, 3) == 1) THEN
                  !               precip wanted too, so flag for both
                  Metseg(Nrch, 3) = 3
               ELSE
                  !               evap only
                  Metseg(Nrch, 3) = 2
               END IF
            END IF
         END IF

         !         get reach characteristics
         CALL qgetr(rnum, rval)
         Rchslo(Nrch) = rval(1)
         Rchlen(Nrch) = rval(2)
         Rchini(Nrch) = rval(4)

         !         give new reach an id
         j = 0
         Loop_2_1: DO
            !           find first unused reach id
            j = j + 1
            found = 0
            DO i = 1, Nrch - 1
               IF (Rchrid(i) == j) found = 1
            END DO
            IF (found/=1) THEN
               !         found unused reach id
               Rchrid(Nrch) = j

               !         do ftable data
               IF (opval(1) == 1) THEN
                  !           user wants to enter ftable by xy pairs
                  sgrp = 51
                  CALL prntxt(Messfl, Sclu, sgrp)
                  CALL zgtret(iret)
                  IF (iret == 2) THEN
                     !             user wants previous back to first screen
                     prevfg = 1
                  ELSE
                     prevfg = 0
                  END IF
               ELSE IF (opval(1) == 2) THEN
                  !           user wants to enter ftable by trapezoid
                  sgrp = 52
                  CALL q1init(Messfl, Sclu, sgrp)
                  !           set trapezoid characteristics
                  rnum = 5
                  CALL zipr(rnum, r0, rval5)
                  CALL qsetr(rnum, rval5)
                  CALL q1edit(iret)
                  IF (iret/=2) THEN
                     !             user wants to continue, get trapezoid values
                     CALL qgetr(rnum, rval5)
                     !             actual generation of ftable not yet available
                     sgrp = 53
                     CALL prntxt(Messfl, Sclu, sgrp)
                     CALL zgtret(iret)
                     IF (iret == 2) THEN
                        !               user wants previous back to first screen
                        prevfg = 1
                     ELSE
                        prevfg = 0
                     END IF
                  ELSE
                     !             user wants previous, get back to chars screen
                     prevfg = 1
                  END IF
               ELSE IF (opval(1) == 3) THEN
                  !           user wants to read ftable from file
                  sgrp = 61
                  CALL q1init(Messfl, Sclu, sgrp)
                  CALL q1edit(iret)
                  IF (iret == 2) THEN
                     !             user wants previous back to first screen
                     prevfg = 1
                  ELSE
                     !             get unit number for ftable file
                     CALL qgetf(i1, ftunit)
                     prevfg = 0
                     !             user wants ftable from file
                     CALL haddff(Rchrid(Nrch), ftunit(1), ftret)
                     IF (ftret/=0) THEN
                        !               problem reading ftable from file, tell user
                        sgrp = 58
                        CALL prntxt(Messfl, Sclu, sgrp)
                        prevfg = 1
                     END IF
                  END IF
               END IF

               IF (prevfg == 0) THEN
                  !           do second screen of parameters
                  chead = " Reach               Acres of each l" // &
                        &"and use type (up to 12)                   "
                  CALL cvarar(i78, chead, i78, chead1)
                  !           insert reach name into header
                  CALL cvarar(i8, Rchnam(Nrch), i8, chead1(8))
                  CALL zbldwr(i78, chead1, i1, im1, i)

                  !           figure out how many land use types and build header
                  CALL zipc(i78, blnk, chead1)
                  ipos = 4
                  nland = 0
                  i = 12
                  CALL zipi(i, i0, noin)
                  CALL zipr(i, r0, rvalx)
                  DO i = 1, Smxrch
                     !             loop through each perlnd for land use types
                     IF (Landus(i)/="                    ") THEN
                        !               name entered
                        IF (i <= 1) THEN
                           !                 put name in header
                           CALL cvarar(i20, Landus(i), i20, landu1)
                           ipos = ipos + 2
                           chead1(ipos) = landu1(1)
                           ipos = ipos + 1
                           chead1(ipos) = landu1(2)
                           ipos = ipos + 1
                           chead1(ipos) = landu1(3)
                           ipos = ipos + 1
                           chead1(ipos) = landu1(4)
                           !                 put data for this perlnd/reach into screen
                           nland = nland + 1
                           noin(1) = 1
                           !                 see if name same as previous name
                        ELSE IF (Landus(i)/=Landus(i - 1)) THEN
                           !                   need to put this name in header
                           CALL cvarar(i20, Landus(i), i20, landu1)
                           ipos = ipos + 2
                           chead1(ipos) = landu1(1)
                           ipos = ipos + 1
                           chead1(ipos) = landu1(2)
                           ipos = ipos + 1
                           chead1(ipos) = landu1(3)
                           ipos = ipos + 1
                           chead1(ipos) = landu1(4)
                           !                   put data for this perlnd/reach into screen
                           nland = nland + 1
                           !                   keep track of how many perlnds in each land use class
                           noin(ipos - 8 - ((nland - 1) * 4)) = 1
                        ELSE
                           !                   already have name in header,
                           !                   increment count of number of perlnds in this class
                           noin(ipos - 8 - ((nland - 1) * 4)) = noin(ipos - 8 - ((nland - 1) * 4)) &
                                 + 1
                        END IF
                     END IF
                  END DO

                  !           put impervious acreage into buffer
                  ipos = ipos + 3
                  chead1(ipos) = "I"
                  ipos = ipos + 1
                  chead1(ipos) = "M"
                  ipos = ipos + 1
                  chead1(ipos) = "P"
                  ipos = ipos + 1
                  chead1(ipos) = " "
                  CALL zbldwr(i78, chead1, i0, im1, i)

                  CALL zmnsst

                  !           fill tbuff with upstream and downstream reaches
                  i = 150
                  CALL zipc(i, blnk, tbuffx)
                  inum = 1
                  rnum = 12
                  cnum = 13
                  dnum = 1
                  tlen = 150
                  ivalx(1, 1) = 0
                  dvalx(1, 1) = 0
                  i = 39
                  CALL zipi(i, i0, cvalx)
                  cvalx(13, 1, 1) = 1

                  !           save values of land areas for later checking
                  i = 12
                  CALL copyr(i, rvalx, rvalsv)

                  sgrp = 82
                  CALL qrescz(Messfl, Sclu, sgrp, inum, rnum, dnum, cnum, i1, i0, tlen, ivalx, &
                        & rvalx, dvalx, cvalx, tbuffx)
                  CALL zgtret(iret)
                  prevfg = 0

                  IF (iret == 1) THEN
                     !             user wants to continue
                     !             process land acreages
                     perfst = 1
                     DO j = 1, 50
                        !               initialize land acreages to zero
                        Landac(j, Nrch) = 0.0
                     END DO
                     DO j = 1, 20
                        !               initialize land acreages to zero
                        Impacr(j, Nrch) = 0.0
                     END DO

                     DO j = 1, nland
                        IF ((abs(rvalx(j, 1) - rvalsv(j, 1)) > 0.999 .AND. rvalx(j, 1) > 99.999) &
                              .OR. &
                              & (abs(rvalx(j, 1) - rvalsv(j, 1)) > 0.0999 .AND. rvalx(j, 1) < &
                              99.999)) THEN
                           !                 value has changed
                           !                 figure out which landac values reflect this one
                           perlst = perfst + noin(j) - 1
                           !                 sum of landac(i,perfst)..(i,perlst) must equal table
                           ! val
                           !                 came in with a zero,
                           !                 factor acreage equally over all perlnds for this lu
                           DO k = perfst, perlst
                              Landac(k, Nrch) = rvalx(j, 1) / (perlst - perfst + 1)
                           END DO
                        END IF
                        !               keep track of which perlnd for next time through
                        perfst = perfst + noin(j)
                     END DO

                     !             now check implnd land use acreages
                     i = Nrch
                     j = nland + 1
                     IF ((abs(rvalx(j, 1) - rvalsv(j, i)) > 0.999 .AND. rvalx(j, 1) > 99.999) .OR. &
                           & (abs(rvalx(j, 1) - rvalsv(j, i)) > 0.0999 .AND. rvalx(j, 1) < 99.999))&
                           THEN
                        !               value has changed
                        !               figure out which impacr values reflect this one
                        !               sum of impacr(i, ) must equal table val
                        !               came in with a zero,
                        !               factor acreage equally over all implnds for this lu
                        DO k = 1, Nimp
                           Impacr(k, i) = rvalx(j, 1) / (Nimp)
                        END DO
                     END IF

                     !             put output flag back
                     Rchtmp(Nrch) = cvalx(13, 1, 1) - 1

                     !             put upstream/downstream connections back
                     ipos = 0
                     i = 7
                     CALL zipi(i, i0, upst)
                     DO j = 49, 104, 8
                        CALL carvar(i8, tbuffx(j, 1), i8, tmpnam)
                        IF (tmpnam/=" ") THEN
                           !                 a connection was entered, is it valid
                           DO k = 1, Nrch - 1
                              IF (tmpnam == Rchnam(k)) THEN
                                 !                     valid upstream connection,
                                 !                     need to add it
                                 ipos = ipos + 1
                                 upst(ipos) = Rchrid(k)
                                 Numnet = Numnet + 1
                                 Rchnet(Numnet, 1) = k
                                 Rchnet(Numnet, 2) = Nrch
                              END IF
                           END DO
                        END IF
                     END DO

                     !             now put downstream connections back
                     ipos = 0
                     i = 7
                     CALL zipi(i, i0, downst)
                     DO j = 105, 144, 8
                        CALL carvar(i8, tbuffx(j, 1), i8, tmpnam)
                        IF (tmpnam/=" ") THEN
                           !                 a connection was entered, is it valid
                           DO k = 1, Nrch - 1
                              IF (tmpnam == Rchnam(k)) THEN
                                 !                     valid downstream connection,
                                 !                     need to add it
                                 ipos = ipos + 1
                                 downst(ipos) = Rchrid(k)
                                 Numnet = Numnet + 1
                                 Rchnet(Numnet, 2) = k
                                 Rchnet(Numnet, 1) = Nrch
                              END IF
                           END DO
                        END IF
                     END DO

                     !             add this reach in uci file records
                     i = 3
                     CALL haddop(i, Rchrid(Nrch), downst, upst, Rchrid(cval1(1)))
                     !               user wants to default ftable
                     IF (opval(1) == 4) CALL haddft(Rchrid(Nrch), Rchrid(cval1(1)))
                  ELSE IF (iret == 2) THEN
                     !             user wants previous back to first screen
                     prevfg = 1
                  END IF
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
      IF (prevfg == 1) THEN
         !       before returning to first screen need to remove reach already added
         CALL hdelft(Rchrid(Nrch), i1)
         Nrch = Nrch - 1
      END IF
      IF (prevfg/=1) THEN
         !     turn previous off
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE ssmadd


SUBROUTINE ssmdel(Messfl, Sclu, Smxrch, Rchtmp, Anawdm, Metseg, Rchlen, Rchini, Landac, Impacr, &
      & Rchnet, Numnet, Nrch, Rchnam, Rchrid, Rchslo)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Smxrch
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Rchtmp
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Anawdm
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch, 3) :: Metseg
   REAL, INTENT(INOUT), DIMENSION(Smxrch) :: Rchlen
   REAL, INTENT(INOUT), DIMENSION(Smxrch) :: Rchini
   REAL, INTENT(INOUT), DIMENSION(50, Smxrch) :: Landac
   REAL, INTENT(INOUT), DIMENSION(20, Smxrch) :: Impacr
   INTEGER, INTENT(INOUT), DIMENSION(7 * Smxrch, 2) :: Rchnet
   INTEGER, INTENT(INOUT) :: Numnet
   INTEGER, INTENT(INOUT) :: Nrch
   CHARACTER(8), INTENT(INOUT), DIMENSION(48) :: Rchnam
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Rchrid
   REAL, INTENT(INOUT), DIMENSION(Smxrch) :: Rchslo
   !
   ! Local variable declarations
   !
   INTEGER :: cnum, delrch, i, i0, i1, i2, i8, iret, j, k, l, opcnt, oplen, sgrp
   INTEGER, DIMENSION(2) :: cval1, cval3, ival2, mnsel, mxsel
   INTEGER, DIMENSION(7) :: downst, upst
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   INTEGER, DIMENSION(6) :: ival
   INTEGER, DIMENSION(3) :: opval
   REAL, DIMENSION(13) :: rval
   CHARACTER(1), DIMENSION(520) :: urspst
   EXTERNAL cvarar, hdelft, hdelop, q1edit, q1init, qgetco, qgetop, qscset, qsetco, qsetop, zipi, &
         & zlimit, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a reach from an existing scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen message cluster
   !     SMXRCH - maximum number of reaches
   !     RCHTMP - array of wdm output desired flags
   !     ANAWDM - array of reach data set numbers
   !     NUMNET - number of network connections
   !     METSEG - associated met segment for each reach
   !     RCHNET - reach to reach source/target pairs
   !     RCHLEN - length of each reach
   !     LANDAC - acres flowing into each reach from each perlnd
   !     RCHINI - initial volume in each reach
   !     IMPACR - number of acres from each implnd to each reach
   !     NRCH   - number of reaches in this scenario
   !     RCHNAM - array of names of each reach
   !     RCHRID - array of rchres ids
   !     RCHSLO - slope of reach

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i8 = 8

   !     set valid values to choose to delete
   ival(1) = 0
   rval(1) = 0.0
   dval(1) = 0.0
   cval3(1) = Nrch
   cval3(2) = 0
   ival2(1) = 8
   ival2(2) = 0
   DO i = 1, Nrch
      !       fill in each valid reach name
      CALL cvarar(i8, Rchnam(i), i8, urspst(((i - 1) * 8) + 1))
   END DO
   !     clear out existing invalids
   cval1(1) = 0
   cval1(2) = 0
   CALL qscset(i1, i1, i1, i2, i2, ival, ival, ival, rval, rval, rval, dval, dval, dval, cval1, &
         & cval3, cval1, ival2, urspst)
   cval1(1) = 1
   cval1(2) = 0
   CALL qscset(i1, i1, i1, i2, i2, ival, ival, ival, rval, rval, rval, dval, dval, dval, cval1, &
         & cval3, cval1, ival2, urspst)

   sgrp = 43
   CALL q1init(Messfl, Sclu, sgrp)

   !     allow previous
   i = 4
   CALL zstcma(i, i1)

   !     set reach name
   cnum = 1
   CALL qsetco(cnum, cval1)

   !     set reconnect option
   opcnt = 1
   oplen = 1
   mxsel(1) = 1
   mnsel(1) = 0
   opval(1) = 0
   CALL qsetop(opcnt, oplen, mxsel, mnsel, opval)

   CALL zlimit
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !       user wants to continue

      CALL qgetco(cnum, cval1)
      delrch = Rchrid(cval1(1))
      IF (cval1(1) < Nrch) THEN
         !         not last reach deleted, need to pack
         DO i = cval1(1), Nrch - 1
            Rchnam(i) = Rchnam(i + 1)
            Rchlen(i) = Rchlen(i + 1)
            Rchslo(i) = Rchslo(i + 1)
            Metseg(i, 1) = Metseg(i + 1, 1)
            Metseg(i, 2) = Metseg(i + 1, 2)
            Metseg(i, 3) = Metseg(i + 1, 3)
            Rchtmp(i) = Rchtmp(i + 1)
            Anawdm(i) = Anawdm(i + 1)
            Rchini(i) = Rchini(i + 1)
            Rchrid(i) = Rchrid(i + 1)
            DO j = 1, 50
               Landac(j, i) = Landac(j, i + 1)
            END DO
            DO j = 1, 20
               Impacr(j, i) = Impacr(j, i + 1)
            END DO
         END DO
      END IF

      !       remove any connections involving this reach
      k = Numnet
      j = 1
      Loop_1_1: DO
         IF (Rchnet(j, 2) == cval1(1) .OR. Rchnet(j, 1) == cval1(1)) THEN
            !           remove this connection
            DO l = j, k
               Rchnet(l, 1) = Rchnet(l + 1, 1)
               Rchnet(l, 2) = Rchnet(l + 1, 2)
            END DO
            Numnet = Numnet - 1
         ELSE
            !           check next record
            j = j + 1
         END IF
         IF (j > k) THEN

            Nrch = Nrch - 1

            CALL qgetop(oplen, opval)
            IF (opval(1) == 1) THEN
               !         user wants reconnect option
               l = 0
               k = 0
               i = 7
               CALL zipi(i, i0, upst)
               CALL zipi(i, i0, downst)
               !         store what is up and down stream from here
               DO j = 1, Numnet
                  IF (Rchnet(j, 1) == cval1(1)) THEN
                     !             downstream reach
                     k = k + 1
                     downst(k) = Rchnet(j, 2)
                  ELSE IF (Rchnet(j, 2) == cval1(1)) THEN
                     !             upstream reach
                     l = l + 1
                     upst(l) = Rchnet(j, 1)
                  END IF
               END DO
               !         do reconnect option
               DO i = 1, 7
                  DO j = 1, 7
                     IF (upst(i) > 0 .AND. downst(j) > 0) THEN
                        !               we need to add a connection
                        Numnet = Numnet + 1
                        Rchnet(Numnet, 1) = upst(i)
                        Rchnet(Numnet, 2) = downst(j)
                     END IF
                  END DO
               END DO
            END IF

            DO i = 1, Numnet
               !           needs to be decremented
               IF (Rchnet(i, 1) > cval1(1)) Rchnet(i, 1) = Rchnet(i, 1) - 1
               !           needs to be decremented
               IF (Rchnet(i, 2) > cval1(1)) Rchnet(i, 2) = Rchnet(i, 2) - 1
            END DO

            !       call routine to remove this reach from hspf data structure
            i = 3
            CALL hdelop(i, delrch)
            !       remove ftable for this reach
            CALL hdelft(delrch, i1)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1

   END IF

   !     turn previous off
   i = 4
   CALL zstcma(i, i0)

END SUBROUTINE ssmdel


SUBROUTINE ssmchr(Messfl, Sclu, Smxrch, Nimp, Landus, Rchtmp, Pcpnam, Evpnam, Pcpdsn, Evpdsn, &
      & Metseg, Rchlen, Rchini, Landac, Impacr, Rchnet, Numnet, Nrch, Rchnam, Rchslo)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Smxrch
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Nimp
   CHARACTER(20), DIMENSION(Smxrch) :: Landus
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Rchtmp
   CHARACTER(8), DIMENSION(5) :: Pcpnam
   CHARACTER(8), DIMENSION(5) :: Evpnam
   INTEGER, INTENT(IN), DIMENSION(5) :: Pcpdsn
   INTEGER, INTENT(IN), DIMENSION(5) :: Evpdsn
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch, 3) :: Metseg
   REAL, INTENT(INOUT), DIMENSION(Smxrch) :: Rchlen
   REAL, INTENT(INOUT), DIMENSION(Smxrch) :: Rchini
   REAL, INTENT(INOUT), DIMENSION(50, Smxrch) :: Landac
   REAL, INTENT(INOUT), DIMENSION(20, Smxrch) :: Impacr
   INTEGER, INTENT(INOUT), DIMENSION(7 * Smxrch, 2) :: Rchnet
   INTEGER, INTENT(INOUT) :: Numnet
   INTEGER, INTENT(IN) :: Nrch
   CHARACTER(8), DIMENSION(48) :: Rchnam
   REAL, INTENT(INOUT), DIMENSION(Smxrch) :: Rchslo
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   CHARACTER(78) :: chead
   CHARACTER(1), DIMENSION(78) :: chead1
   REAL, EXTERNAL :: chrdec
   CHARACTER(8) :: cnone, tmpnam
   INTEGER :: cnum, dnum, found, ftret, i, i0, i1, i20, i3, i4, i5, i78, i8, im1, inum, ipos, &
         & iret, j, k, nevp, nland, nmflds, npcp, opcnt, oplen, perfst, perlst, prevfg, rnum, &
         & sgrp, tlen
   CHARACTER(1), DIMENSION(5) :: ctemp
   INTEGER, DIMENSION(3) :: cval1, opval
   INTEGER, DIMENSION(13) :: cval3, ival2, vlinfg
   INTEGER, DIMENSION(1) :: cval4, ftunit
   INTEGER, DIMENSION(13, 3, 1) :: cvalx
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   REAL(KIND=REAL64), DIMENSION(1, 1) :: dvalx
   INTEGER, DIMENSION(6) :: ival
   INTEGER, DIMENSION(1, 1) :: ivalx
   CHARACTER(1), DIMENSION(20) :: landu1
   INTEGER, DIMENSION(2) :: mnsel, mxsel
   INTEGER, DIMENSION(12) :: noin
   REAL :: r0, rfact
   REAL, DIMENSION(4) :: rdef, rmax, rmin
   REAL, DIMENSION(13) :: rval
   REAL, DIMENSION(12, 48) :: rvalsv
   REAL, DIMENSION(12, 1) :: rvalx
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(1), DIMENSION(150, 1) :: tbuffx
   CHARACTER(1), DIMENSION(520) :: urspst
   EXTERNAL carvar, copyr, cvarar, decchx, haddff, hdelft, prntxt, q1edit, q1init, qgetco, qgetf, &
         & qgetop, qgetr, qrescz, qscset, qsetco, qsetop, qsetr, zbldwr, zgtret, zipc, zipi, &
         & zipr, zlimit, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify characteristics of a reach

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen message cluster
   !     SMXRCH - maximum number of reaches
   !     RCHTMP - array of reach data set numbers
   !     PCPNAM - precip station names
   !     EVPNAM - evap station names
   !     PCPDSN - precip data set numbers
   !     EVPDSN - evap data set numbers
   !     NUMNET - number of network connections
   !     NIMP   - number of impervious areas
   !     METSEG - associated met segment for each reach
   !     RCHNET - reach to reach source/target pairs
   !     RCHLEN - length of each reach
   !     LANDAC - acres flowing into each reach from each perlnd
   !     RCHINI - initial volume in each reach
   !     IMPACR - number of acres from each implnd to each reach
   !     LANDUS - array of land use types for each perlnd
   !     NRCH   - number of reaches in this scenario
   !     RCHNAM - array of names of each reach
   !     RCHSLO - slope of reach

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   im1 = -1
   r0 = 0.0
   i1 = 1
   i3 = 3
   i4 = 4
   i5 = 5
   i20 = 20
   i8 = 8
   i78 = 78
   blnk = " "

   !     do first screen to specify reach desired
   cval1(1) = 1
   100 prevfg = 0
   ival(1) = 0
   rval(1) = 0.0
   dval(1) = 0.0
   cval3(1) = Nrch
   ival2(1) = 8
   i = 520
   CALL zipc(i, blnk, urspst)
   DO i = 1, Nrch
      !         fill in each valid reach name
      CALL cvarar(i8, Rchnam(i), i8, urspst(((i - 1) * 8) + 1))
   END DO
   !       clear out invalids
   cval4(1) = 0
   CALL qscset(i1, i1, i1, i1, i1, ival, ival, ival, rval, rval, rval, dval, dval, dval, cval4, &
         & cval3, cval1, ival2, urspst)
   cval4(1) = 1
   CALL qscset(i1, i1, i1, i1, i1, ival, ival, ival, rval, rval, rval, dval, dval, dval, cval4, &
         & cval3, cval1, ival2, urspst)

   sgrp = 39
   CALL q1init(Messfl, Sclu, sgrp)

   !       allow previous
   i = 4
   CALL zstcma(i, i1)
   !       set reach name
   cnum = 1
   CALL qsetco(cnum, cval1)

   CALL zlimit
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !         user wants to continue
      CALL qgetco(cnum, cval1)
      !         proceed with first screen of parameters
      opval(1) = 4
      opval(2) = 0
      opval(3) = 0
      Loop_1_1: DO
         !           set valid values for each field
         ival(1) = 0
         rmin(1) = 0.0
         rmin(2) = 0.01
         rmin(3) = 0.0
         rmin(4) = 0.0
         rmax(1) = -999
         rmax(2) = -999
         rmax(3) = -999
         rmax(4) = -999
         rdef(1) = 0.0
         rdef(2) = 0.01
         rdef(3) = 0.0
         rdef(4) = 0.0
         dval(1) = 0.0
         cval1(2) = 1
         ival2(1) = 8
         ival2(2) = 0
         ival2(3) = 0
         ival2(4) = 0
         ival2(5) = 0
         ival2(6) = 0
         ival2(7) = 0
         ival2(8) = 0
         ival2(9) = 0
         ival2(10) = 0
         ival2(11) = 8
         ival2(12) = 0
         ival2(13) = 8
         DO i = 1, Nrch
            !             fill in each valid reach name
            CALL cvarar(i8, Rchnam(i), i8, urspst(((i - 1) * 8) + 1))
         END DO

         !           set valid prcp station names
         npcp = 0
         DO i = 1, 5
            !             count how many pcp stations
            !               valid met station, count it
            IF (Pcpnam(i)/=" ") npcp = npcp + 1
         END DO
         IF (npcp > 0) THEN
            !             some station names exist
            cnone = "NONE    "
            CALL cvarar(i8, cnone, i8, urspst((1 + (8 * Nrch))))
            DO i = 1, npcp
               !               fill in each valid met station name
               CALL cvarar(i8, Pcpnam(i), i8, urspst(((i - 1) * 8) + 9 + (8 * Nrch)))
            END DO
         END IF
         !           set valid evap station names
         nevp = 0
         DO i = 1, 5
            !             count how many evp stations
            !               valid evp station, count it
            IF (Evpnam(i)/=" ") nevp = nevp + 1
         END DO
         IF (nevp > 0) THEN
            !             some station names exist
            cnone = "NONE    "
            CALL cvarar(i8, cnone, i8, urspst((9 + (8 * Nrch) + (8 * npcp))))
            DO i = 1, nevp
               !               fill in each valid evp station name
               CALL cvarar(i8, Evpnam(i), i8, urspst(((i - 1) * 8) + 17 + (8 * Nrch) + (8 * npcp)))
            END DO
         END IF

         cval3(1) = Nrch
         cval3(2) = 0
         cval3(3) = 0
         cval3(4) = 0
         cval3(5) = 0
         cval3(6) = 0
         cval3(7) = 0
         cval3(8) = 0
         cval3(9) = 0
         cval3(10) = 0
         cval3(11) = npcp + 1
         cval3(12) = 0
         cval3(13) = nevp + 1
         i = 3
         nmflds = 13
         CALL zipi(nmflds, i0, vlinfg)
         vlinfg(1) = 1
         vlinfg(11) = 1
         vlinfg(13) = 1
         CALL qscset(i1, i4, i1, i, nmflds, ival, ival, ival, rmin, rmax, rdef, dval, dval, dval, &
               & vlinfg, cval3, cval1, ival2, urspst)

         sgrp = 44
         CALL q1init(Messfl, Sclu, sgrp)

         !           allow previous
         i = 4
         CALL zstcma(i, i1)

         !           set met segment for this reach
         cnum = 3
         !           find which pcp name
         DO i = 1, 5
            !               this is the name we want
            IF (Pcpdsn(i) == Metseg(cval1(1), 1)) cval1(2) = i + 1
         END DO
         !           find which evp name
         DO i = 1, 5
            !               this is the name we want
            IF (Evpdsn(i) == Metseg(cval1(1), 2)) cval1(3) = i + 1
         END DO
         !             no pcp segment for this reach, use 'none'
         IF (Metseg(cval1(1), 1) < 1) cval1(2) = 1
         !             no evp segment for this reach, use 'none'
         IF (Metseg(cval1(1), 2) < 1) cval1(3) = 1
         CALL qsetco(cnum, cval1)

         !           set reach characteristics
         rnum = 4
         rval(1) = Rchslo(cval1(1))
         rval(2) = Rchlen(cval1(1))
         rval(3) = 0.0
         rval(4) = Rchini(cval1(1))
         CALL qsetr(rnum, rval)

         !           set ftable options and prec/evap met segment options
         opcnt = 2
         oplen = 3
         mxsel(1) = 1
         mnsel(1) = 1
         mxsel(2) = 2
         mnsel(2) = 0
         IF (Metseg(cval1(1), 3) == 1 .OR. Metseg(cval1(1), 3) == 3) THEN
            !             precip considered, set option on
            opval(2) = 1
         ELSE
            opval(2) = 0
         END IF
         IF (Metseg(cval1(1), 3)/=2 .AND. Metseg(cval1(1), 3)/=3) THEN
            opval(3) = 0
            !             evap considered, set option on
         ELSE IF (opval(2) == 0) THEN
            opval(2) = 2
         ELSE
            opval(3) = 2
         END IF
         CALL qsetop(opcnt, oplen, mxsel, mnsel, opval)

         prevfg = 0
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !             user wants to continue
            CALL qgetco(cnum, cval1)
            CALL qgetr(rnum, rval)
            !             get reach length and initial volume
            Rchslo(cval1(1)) = rval(1)
            Rchlen(cval1(1)) = rval(2)
            Rchini(cval1(1)) = rval(4)
            CALL qgetop(oplen, opval)
            !             get associated pcp segment
            IF (cval1(2) == 1) THEN
               !               no associated segment
               Metseg(cval1(1), 1) = 0
            ELSE
               !               have an associated segment
               Metseg(cval1(1), 1) = Pcpdsn(cval1(2) - 1)
            END IF
            !             get associated evp segment
            IF (cval1(3) == 1) THEN
               !               no associated segment
               Metseg(cval1(1), 2) = 0
            ELSE
               !               have an associated segment
               Metseg(cval1(1), 2) = Evpdsn(cval1(3) - 1)
            END IF
            Metseg(cval1(1), 3) = -99
            !               prcp segment has been specified and wanted
            IF (Metseg(cval1(1), 1) > 0 .AND. opval(2) == 1) Metseg(cval1(1), 3) = 1
            IF (Metseg(cval1(1), 2) > 0) THEN
               !               evap segment has been specified
               IF (opval(2) == 2 .OR. opval(3) == 2) THEN
                  !                 evap wanted
                  IF (Metseg(cval1(1), 3) == 1) THEN
                     !                   precip wanted too, so flag for both
                     Metseg(cval1(1), 3) = 3
                  ELSE
                     !                   evap only
                     Metseg(cval1(1), 3) = 2
                  END IF
               END IF
            END IF

            !             do ftable data
            IF (opval(1) == 1) THEN
               !               user wants to enter ftable by xy pairs
               sgrp = 55
               CALL prntxt(Messfl, Sclu, sgrp)
               CALL zgtret(iret)
               IF (iret == 2) THEN
                  !                 user wants previous back
                  prevfg = 1
               ELSE
                  prevfg = 0
               END IF
            ELSE IF (opval(1) == 2) THEN
               !               user wants to enter ftable by trapezoid
               sgrp = 56
               CALL q1init(Messfl, Sclu, sgrp)
               !               set trapezoid characteristics
               rnum = 5
               CALL zipr(rnum, r0, rval)
               CALL qsetr(rnum, rval)
               CALL q1edit(iret)
               IF (iret/=2) THEN
                  !                 user wants to continue, get trapezoid values
                  CALL qgetr(rnum, rval)
                  !                 actual generation of ftable not yet available
                  sgrp = 57
                  CALL prntxt(Messfl, Sclu, sgrp)
                  CALL zgtret(iret)
                  IF (iret == 2) THEN
                     !                   user wants previous
                     prevfg = 1
                  ELSE
                     prevfg = 0
                  END IF
               ELSE
                  !                 user wants previous
                  prevfg = 1
               END IF
            ELSE IF (opval(1) == 3) THEN
               !               user wants to read ftable from file
               sgrp = 62
               CALL q1init(Messfl, Sclu, sgrp)
               CALL q1edit(iret)
               IF (iret == 2) THEN
                  !                 user wants previous back to first screen
                  prevfg = 1
               ELSE
                  !                 get unit number for ftable file
                  CALL qgetf(i1, ftunit)
                  prevfg = 0
                  !                 user wants ftable from file
                  CALL haddff(cval1(1), ftunit(1), ftret)
                  IF (ftret/=0) THEN
                     !                   problem reading ftable from file, tell user
                     sgrp = 58
                     CALL prntxt(Messfl, Sclu, sgrp)
                     prevfg = 1
                  ELSE
                     !                   read in okay, delete old version
                     j = 2
                     CALL hdelft(cval1(1), j)
                  END IF
               END IF
            END IF

            IF (prevfg == 0) THEN
               !               user wants to continue
               !               do second screen of parameters
               chead = " Reach               Acres of each l" // &
                     &"and use type (up to 12)                   "
               CALL cvarar(i78, chead, i78, chead1)
               !               insert reach name into header
               CALL cvarar(i8, Rchnam(cval1(1)), i8, chead1(8))
               CALL zbldwr(i78, chead1, i1, im1, i)
               !               figure out how many land use types and build header
               CALL zipc(i78, blnk, chead1)
               ipos = 4
               nland = 0
               i = 12
               CALL zipi(i, i0, noin)
               CALL zipr(i, r0, rvalx)
               DO i = 1, Smxrch
                  !                 loop through each perlnd for land use types
                  IF (Landus(i)/="                    ") THEN
                     !                   name entered
                     IF (i <= 1) THEN
                        !                     put name in header
                        CALL cvarar(i20, Landus(i), i20, landu1)
                        ipos = ipos + 2
                        chead1(ipos) = landu1(1)
                        ipos = ipos + 1
                        chead1(ipos) = landu1(2)
                        ipos = ipos + 1
                        chead1(ipos) = landu1(3)
                        ipos = ipos + 1
                        chead1(ipos) = landu1(4)
                        !                     put data for this perlnd/reach into screen
                        nland = nland + 1
                        rvalx(nland, 1) = Landac(i, cval1(1))
                        noin(1) = 1
                        !                     see if name same as previous name
                     ELSE IF (Landus(i)/=Landus(i - 1)) THEN
                        !                       need to put this name in header
                        CALL cvarar(i20, Landus(i), i20, landu1)
                        ipos = ipos + 2
                        chead1(ipos) = landu1(1)
                        ipos = ipos + 1
                        chead1(ipos) = landu1(2)
                        ipos = ipos + 1
                        chead1(ipos) = landu1(3)
                        ipos = ipos + 1
                        chead1(ipos) = landu1(4)
                        !                       put data for this perlnd/reach into screen
                        nland = nland + 1
                        rvalx(nland, 1) = Landac(i, cval1(1))
                        !                       keep track of how many perlnds in each land use
                        ! class
                        noin(ipos - 8 - ((nland - 1) * 4)) = 1
                     ELSE
                        !                       already have name in header,
                        !                       put data for this perlnd/reach into screen
                        rvalx(nland, 1) = Landac(i, cval1(1)) + rvalx(nland, 1)
                        !                       increment count of number of perlnds in this class
                        noin(ipos - 8 - ((nland - 1) * 4)) = noin(ipos - 8 - ((nland - 1) * 4)) + 1
                     END IF
                  END IF
               END DO
               !               put implnd name into header
               ipos = ipos + 3
               chead1(ipos) = "I"
               ipos = ipos + 1
               chead1(ipos) = "M"
               ipos = ipos + 1
               chead1(ipos) = "P"
               ipos = ipos + 1
               chead1(ipos) = " "
               !               put implnd data into buffer
               DO i = 1, 20
                  rvalx(nland + 1, 1) = Impacr(i, cval1(1)) + rvalx(nland + 1, 1)
               END DO
               CALL zbldwr(i78, chead1, i0, im1, i)
               CALL zmnsst

               !               fill tbuff with upstream and downstream reaches
               i = 150
               CALL zipc(i, blnk, tbuffx)
               !               look through reach network array to see if any reaches
               !               are upstream of this one
               k = 49
               DO j = 1, Numnet
                  IF (Rchnet(j, 2) == cval1(1)) THEN
                     !                   found an upstream reach
                     CALL cvarar(i8, Rchnam(Rchnet(j, 1)), i8, tbuffx(k, 1))
                     k = k + 8
                  END IF
               END DO
               k = 105
               DO j = 1, Numnet
                  IF (Rchnet(j, 1) == cval1(1)) THEN
                     !                   found a downstream reach
                     CALL cvarar(i8, Rchnam(Rchnet(j, 2)), i8, tbuffx(k, 1))
                     k = k + 8
                  END IF
               END DO

               i = 39
               CALL zipi(i, i0, cvalx)
               !               find out if analysis is wanted for this reach
               IF (Rchtmp(cval1(1)) == 0) THEN
                  !                 no analysis wanted
                  cvalx(13, 1, 1) = 1
               ELSE IF (Rchtmp(cval1(1)) > 0) THEN
                  !                 analysis wanted
                  cvalx(13, 1, 1) = 2
               END IF

               inum = 1
               rnum = 12
               cnum = 13
               dnum = 1
               tlen = 150
               ivalx(1, 1) = 0
               dvalx(1, 1) = 0
               !               need to make sure number fits in field
               DO j = 1, 12
                  IF (rvalx(j, 1) > 999.0) THEN
                     !                   convert to char string
                     CALL decchx(rvalx(j, 1), i5, i3, i0, ctemp)
                     !                   convert back to real
                     rvalx(j, 1) = chrdec(i4, ctemp)
                  END IF
               END DO
               !               save values of land areas for later checking
               i = 12
               CALL copyr(i, rvalx, rvalsv)

               sgrp = 81
               CALL qrescz(Messfl, Sclu, sgrp, inum, rnum, dnum, cnum, i1, i0, tlen, ivalx, rvalx, &
                     & dvalx, cvalx, tbuffx)

               CALL zgtret(iret)
               prevfg = 0
               IF (iret == 1) THEN
                  !                 user wants to continue
                  !                 process land acreages
                  perfst = 1
                  DO j = 1, 12
                     IF ((abs(rvalx(j, 1) - rvalsv(j, 1)) > 0.999 .AND. rvalx(j, 1) > 99.999) .OR. &
                           & (abs(rvalx(j, 1) - rvalsv(j, 1)) > 0.0999 .AND. rvalx(j, 1) < 99.999))&
                           THEN
                        !                     value has changed
                        !                     figure out which landac values reflect this one
                        perlst = perfst + noin(j) - 1
                        !                     sum of landac(i,perfst)..(i,perlst) must equal table
                        ! val
                        IF (abs(rvalsv(j, 1)) > 1.0E-5) THEN
                           !                       not a zero value to start
                           rfact = rvalx(j, 1) / rvalsv(j, 1)
                           !                       scale values of landac accordingly
                           DO k = perfst, perlst
                              Landac(k, cval1(1)) = Landac(k, cval1(1)) * rfact
                           END DO
                        ELSE
                           !                       came in with a zero,
                           !                       factor acreage equally over all perlnds for this
                           ! lu
                           DO k = perfst, perlst
                              Landac(k, cval1(1)) = rvalx(j, 1) / (perlst - perfst + 1)
                           END DO
                        END IF
                     END IF
                     !                   keep track of which perlnd for next time through
                     perfst = perfst + noin(j)
                  END DO

                  !                 check for changes in impervious areas
                  i = cval1(1)
                  j = nland + 1
                  IF ((abs(rvalx(j, 1) - rvalsv(j, 1)) > 0.999 .AND. rvalx(j, 1) > 99.999) .OR. &
                        & (abs(rvalx(j, 1) - rvalsv(j, 1)) > 0.0999 .AND. rvalx(j, 1) < 99.999)) &
                        THEN
                     !                   value has changed
                     !                   figure out which impacr values reflect this one
                     !                   sum of impacr(i, ) must equal table val
                     IF (abs(rvalsv(j, 1)) > 1.0E-5) THEN
                        !                     not a zero value to start
                        rfact = rvalx(j, 1) / rvalsv(j, 1)
                        !                     scale values of impacr accordingly
                        DO k = 1, Nimp
                           Impacr(k, i) = Impacr(k, i) * rfact
                        END DO
                     ELSE
                        !                     came in with a zero,
                        !                     factor acreage equally over all implnds for this lu
                        DO k = 1, Nimp
                           Impacr(k, i) = rvalx(j, 1) / (Nimp)
                        END DO
                     END IF
                  END IF

                  !                 put analysis flag back
                  Rchtmp(cval1(1)) = cvalx(13, 1, 1) - 1

                  !                 put upstream/downstream connections back
                  DO j = 49, 104, 8
                     CALL carvar(i8, tbuffx(j, 1), i8, tmpnam)
                     IF (tmpnam/=" ") THEN
                        !                     a connection was entered, is it valid
                        DO k = 1, Nrch
                           IF (tmpnam == Rchnam(k)) THEN
                              !                         valid upstream connection,
                              !                         is it already there?
                              found = 0
                              DO i = 1, Numnet
                                 IF (Rchnet(i, 1) == k .AND. Rchnet(i, 2) == cval1(1)) found = 1
                              END DO
                              IF (found == 0) THEN
                                 !                           need to add it
                                 Numnet = Numnet + 1
                                 Rchnet(Numnet, 1) = k
                                 Rchnet(Numnet, 2) = cval1(1)
                              END IF
                           END IF
                        END DO
                     END IF
                  END DO
                  !                 now look at downstream connections
                  DO j = 105, 144, 8
                     CALL carvar(i8, tbuffx(j, 1), i8, tmpnam)
                     IF (tmpnam/=" ") THEN
                        !                     a connection was entered, is it valid
                        DO k = 1, Nrch
                           IF (tmpnam == Rchnam(k)) THEN
                              !                         valid downstream connection,
                              !                         is it already there?
                              found = 0
                              DO i = 1, Numnet
                                 IF (Rchnet(i, 2) == k .AND. Rchnet(i, 1) == cval1(1)) found = 1
                              END DO
                              IF (found == 0) THEN
                                 !                           need to add it
                                 Numnet = Numnet + 1
                                 Rchnet(Numnet, 2) = k
                                 Rchnet(Numnet, 1) = cval1(1)
                              END IF
                           END IF
                        END DO
                     END IF
                  END DO
                  !                 need to remove unwanted connections,
                  !                 is every connection involving this reach desired?
                  DO i = 1, Numnet
                     !                   see if upstream conns are desired
                     IF (Rchnet(i, 2) == cval1(1)) THEN
                        !                     look for upstream reach in buffer
                        k = 56
                        IF (strfnd(k, tbuffx(49, 1), i8, Rchnam(Rchnet(i, 1))) <= 0) THEN
                           !                       yes, really want it
                           !                       no, get rid of it
                           Numnet = Numnet - 1
                           DO j = i, Numnet
                              Rchnet(j, 1) = Rchnet(j + 1, 1)
                              Rchnet(j, 2) = Rchnet(j + 1, 2)
                           END DO
                        END IF
                     END IF
                  END DO
                  DO i = 1, Numnet
                     !                   see if downstream conns are desired
                     IF (Rchnet(i, 1) == cval1(1)) THEN
                        !                     look for downstream reach in buffer
                        k = 40
                        IF (strfnd(k, tbuffx(105, 1), i8, Rchnam(Rchnet(i, 2))) <= 0) THEN
                           !                       yes, really want it
                           !                       no, get rid of it
                           Numnet = Numnet - 1
                           DO j = i, Numnet
                              Rchnet(j, 1) = Rchnet(j + 1, 1)
                              Rchnet(j, 2) = Rchnet(j + 1, 2)
                           END DO
                        END IF
                     END IF
                  END DO

               ELSE IF (iret == 2) THEN
                  !                 user wants previous back to first screen
                  prevfg = 1
               END IF
            END IF
         ELSE
            !             user wants to return to first screen
            prevfg = 2
         END IF
         IF (prevfg/=1) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (prevfg == 2) GOTO 100

   !     turn previous off
   i = 4
   CALL zstcma(i, i0)

END SUBROUTINE ssmchr


SUBROUTINE gethsp(Smxrch, Dates, Nrch, Rchchr, Ucides, Rchlen, Metseg, Numnet, Rchnet, Landac, &
      & Landus, Anawdm, Rchini, Impacr, Nimp, Implid, Rchrid, Nper, Perlid, Rchslo)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Smxrch
   INTEGER, INTENT(OUT), DIMENSION(6) :: Dates
   INTEGER, INTENT(INOUT) :: Nrch
   CHARACTER(8), DIMENSION(Smxrch) :: Rchchr
   CHARACTER(78) :: Ucides
   REAL, DIMENSION(Smxrch) :: Rchlen
   INTEGER, DIMENSION(Smxrch, 3) :: Metseg
   INTEGER :: Numnet
   INTEGER, INTENT(INOUT), DIMENSION(7 * Smxrch, 2) :: Rchnet
   REAL, INTENT(INOUT), DIMENSION(50, Smxrch) :: Landac
   CHARACTER(20), DIMENSION(Smxrch) :: Landus
   INTEGER, DIMENSION(Smxrch) :: Anawdm
   REAL, DIMENSION(Smxrch) :: Rchini
   REAL, INTENT(INOUT), DIMENSION(20, Smxrch) :: Impacr
   INTEGER, INTENT(INOUT) :: Nimp
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Implid
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Rchrid
   INTEGER, INTENT(INOUT) :: Nper
   INTEGER, INTENT(INOUT), DIMENSION(Smxrch) :: Perlid
   REAL, INTENT(OUT), DIMENSION(Smxrch) :: Rchslo
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(80) :: ctxt
   INTEGER :: found, i, i1, idno, idum, iflg, ipos, j, timp, tper, trch
   CHARACTER(8) :: itmnam
   INTEGER, DIMENSION(700) :: ival
   REAL :: r0
   CHARACTER(1), DIMENSION(8) :: rchnm1
   REAL, DIMENSION(50) :: rval
   EXTERNAL asrti, carvar, cvarar, hgetc, hgetca, hgeti, hgetia, hgetra, qupcas, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get hspf data from data structure for scenario generator

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SMXRCH - maximum number of reaches
   !     DATES  - array of starting/ending dates
   !     NRCH   - number of reaches
   !     RCHCHR - reach names
   !     UCIDES - uci file description
   !     RCHLEN - length of each reach
   !     METSEG - associated met segment for each reach
   !     NUMNET - number of reach to reach network entries
   !     RCHNET - reach to reach source/target pairs
   !     LANDAC - number of acres from each perlnd to each reach
   !     LANDUS - titles of each type of land use
   !     ANAWDM - wdm data set number for each reach
   !     RCHINI - initial volume in each reach
   !     IMPACR - number of acres from each implnd to each reach
   !     NIMP   - number of impervious land segments
   !     RCHRID - ids of each reach
   !     IMPLID - ids of each implnd
   !     NPER   - number of perlnds
   !     PERLID - ids of each perlnd
   !     RCHSLO - slope of each reach

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   r0 = 0.0

   !     get uci file description from global block
   itmnam = "UCIDESCR"
   idno = 0
   CALL hgetc(itmnam, idno, Ucides)

   !     get start and end dates from global block
   itmnam = "SEDATES "
   idno = 0
   CALL hgetc(itmnam, idno, ctxt)
   i = 30
   j = 5
   CALL cvarar(i, ctxt, i, cstr1)
   ipos = -4
   DO i = 1, 6
      ipos = ipos + 5
      Dates(i) = chrint(j, cstr1(ipos))
   END DO

   !     get rchres ids
   itmnam = "RCHID   "
   idno = 0
   Nrch = 0
   Loop_1_5: DO
      CALL hgeti(itmnam, idno, ival(1))
      IF (ival(1)/=-99) THEN
         !         found an operation of this type
         Nrch = Nrch + 1
         Rchrid(Nrch) = ival(1)
      END IF
      IF (ival(1) == -99) THEN
         !     sort rchres ids
         CALL asrti(i1, Nrch, Rchrid, ival)

         !     get perlnd ids
         itmnam = "PERID   "
         idno = 0
         Nper = 0
         DO
            CALL hgeti(itmnam, idno, ival(1))
            IF (ival(1)/=-99) THEN
               !         found an operation of this type
               Nper = Nper + 1
               Perlid(Nper) = ival(1)
            END IF
            IF (ival(1) == -99) THEN
               !     sort perlnd ids
               CALL asrti(i1, Nper, Perlid, ival)

               !     get implnd ids
               itmnam = "IMPID   "
               idno = 0
               Nimp = 0
               DO
                  CALL hgeti(itmnam, idno, ival(1))
                  IF (ival(1)/=-99) THEN
                     !         found an operation of this type
                     Nimp = Nimp + 1
                     Implid(Nimp) = ival(1)
                  END IF
                  IF (ival(1) == -99) THEN
                     !     sort implnd ids
                     CALL asrti(i1, Nimp, Implid, ival)

                     !     get rchres names
                     itmnam = "RCHNAMES"
                     CALL hgetca(itmnam, Nrch, Rchrid, Rchchr)
                     j = 8
                     DO i = 1, Nrch
                        CALL cvarar(j, Rchchr(i), j, rchnm1)
                        CALL qupcas(j, rchnm1)
                        CALL carvar(j, rchnm1, j, Rchchr(i))
                     END DO

                     !     get rchres lengths
                     itmnam = "RCHLEN  "
                     CALL hgetra(itmnam, Nrch, Rchrid, idum, Rchlen)

                     !     get rchres slopes
                     itmnam = "RCHSLO  "
                     CALL hgetra(itmnam, Nrch, Rchrid, idum, rval)
                     !     convert drop to slope
                     DO i = 1, Nrch
                        IF (Rchlen(i) > 1.0E-6) THEN
                           !         reach length is greater than zero
                           Rchslo(i) = rval(i) / Rchlen(i)
                        ELSE
                           Rchslo(i) = 0.0
                        END IF
                     END DO

                     !     get rchres initial volumes
                     itmnam = "RCHVOL  "
                     CALL hgetra(itmnam, Nrch, Rchrid, idum, Rchini)

                     !     get perlnd land use types
                     itmnam = "PERLUTYP"
                     CALL hgetca(itmnam, Nper, Perlid, Landus)
                     IF (Nper < Smxrch) THEN
                        !       blank out rest of names
                        DO i = Nper + 1, Smxrch
                           Landus(i) = "                    "
                        END DO
                     END IF

                     !     get output wdm data set numbers from ext-targets block
                     itmnam = "ANAWDM  "
                     CALL hgetia(itmnam, Nrch, Rchrid, Anawdm)

                     !     for each perlnd, fill array of land acreage to each reach
                     itmnam = "LANDAC  "
                     CALL zipr(50 * Smxrch, r0, Landac)
                     DO
                        CALL hgetc(itmnam, idno, ctxt)
                        IF (ctxt(1:5)/="  -99") THEN
                           !         found a perlnd to rchres record, get rchres, perlnd, rval
                           i = 20
                           CALL cvarar(i, ctxt, i, cstr1)
                           j = 5
                           trch = chrint(j, cstr1(1))
                           !         convert trch to reach sequence number
                           found = 0
                           i = 0
                           Loop_5_1: DO
                              i = i + 1
                              IF (Rchrid(i) == trch) THEN
                                 trch = i
                                 found = 1
                              END IF
                              IF (found/=0) THEN
                                 tper = chrint(j, cstr1(6))
                                 !         convert tper to perlnd sequence number
                                 found = 0
                                 i = 0
                                 DO
                                    i = i + 1
                                    IF (Perlid(i) == tper) THEN
                                       tper = i
                                       found = 1
                                    END IF
                                    IF (found/=0) THEN
                                       j = 10
                                       rval(1) = chrdec(j, ctxt(11:20))
                                       Landac(tper, trch) = Landac(tper, trch) + rval(1)
                                       EXIT Loop_5_1
                                    END IF
                                 END DO
                              END IF
                           END DO Loop_5_1
                        END IF
                        IF (ctxt(1:5) == "  -99") THEN

                           !     for each implnd, fill array of land acreage to each reach
                           itmnam = "IMPACR  "
                           CALL zipr(20 * Smxrch, r0, Impacr)
                           DO
                              CALL hgetc(itmnam, idno, ctxt)
                              IF (ctxt(1:5)/="  -99") THEN
                                 !         found a implnd to rchres record, get rchres, implnd, rval
                                 i = 20
                                 CALL cvarar(i, ctxt, i, cstr1)
                                 j = 5
                                 trch = chrint(j, cstr1(1))
                                 !         convert trch to reach sequence number
                                 found = 0
                                 i = 0
                                 Loop_6_2: DO
                                    i = i + 1
                                    IF (Rchrid(i) == trch) THEN
                                       trch = i
                                       found = 1
                                    END IF
                                    IF (found/=0) THEN
                                       timp = chrint(j, cstr1(6))
                                       !         convert tper to implnd sequence number
                                       found = 0
                                       i = 0
                                       DO
                                          i = i + 1
                                          IF (Implid(i) == timp) THEN
                                             timp = i
                                             found = 1
                                          END IF
                                          IF (found/=0) THEN
                                             j = 10
                                             rval(1) = chrdec(j, ctxt(11:20))
                                             Impacr(timp, trch) = Impacr(timp, trch) + rval(1)
                                             EXIT Loop_6_2
                                          END IF
                                       END DO
                                    END IF
                                 END DO Loop_6_2
                              END IF
                              IF (ctxt(1:5) == "  -99") THEN

                                 !     find number of reach to reach connections
                                 itmnam = "NUMR2R  "
                                 idno = 0
                                 CALL hgeti(itmnam, idno, Numnet)

                                 IF (Numnet > 0) THEN
                                    !       find source of reach to reach connections
                                    itmnam = "R2RSRC  "
                                    CALL zipi(Numnet, i1, ival)
                                    CALL hgetia(itmnam, Numnet, ival, Rchnet(1, 1))
                                    !       need to convert reach ids to reach sequence numbers
                                    DO i = 1, Numnet
                                       j = 0
                                       iflg = 0
                                       Loop_7_3: DO
                                          j = j + 1
                                          IF (Rchnet(i, 1) == Rchrid(j)) THEN
                                             !             found corresponding sequence number
                                             Rchnet(i, 1) = j
                                             iflg = 1
                                          END IF
                                          IF (iflg/=0) EXIT Loop_7_3
                                       END DO Loop_7_3
                                    END DO

                                    !       find target of reach to reach connections
                                    itmnam = "R2RTAR  "
                                    idno = 1
                                    CALL hgetia(itmnam, Numnet, ival, Rchnet(1, 2))
                                    !       need to convert reach ids to reach sequence numbers
                                    DO i = 1, Numnet
                                       j = 0
                                       iflg = 0
                                       Loop_7_4: DO
                                          j = j + 1
                                          IF (Rchnet(i, 2) == Rchrid(j)) THEN
                                             !             found corresponding sequence number
                                             Rchnet(i, 2) = j
                                             iflg = 1
                                          END IF
                                          IF (iflg/=0) EXIT Loop_7_4
                                       END DO Loop_7_4
                                    END DO
                                 END IF

                                 !     find out if prec or evap considered as input to each reach
                                 itmnam = "PRECEVAP"
                                 CALL hgetia(itmnam, Nrch, Rchrid, Metseg(1, 3))

                                 !     find precip dsn assoc with each reach
                                 itmnam = "PREC4RCH"
                                 CALL hgetia(itmnam, Nrch, Rchrid, Metseg(1, 1))

                                 !     find evap dsn assoc with each reach
                                 itmnam = "EVAP4RCH"
                                 CALL hgetia(itmnam, Nrch, Rchrid, Metseg(1, 2))
                                 EXIT Loop_1_5
                              END IF
                           END DO
                        END IF
                     END DO
                  END IF
               END DO
            END IF
         END DO
      END IF
   END DO Loop_1_5

END SUBROUTINE gethsp


SUBROUTINE getmet(Pcpnam, Evpnam, Pcpdsn, Evpdsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), DIMENSION(5) :: Pcpnam
   CHARACTER(8), DIMENSION(5) :: Evpnam
   INTEGER, INTENT(OUT), DIMENSION(5) :: Pcpdsn
   INTEGER, INTENT(OUT), DIMENSION(5) :: Evpdsn
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER :: grpsiz, i, itmp, ldsn, ts, tu
   CHARACTER(8), DIMENSION(2) :: lcon
   CHARACTER(8) :: lloc, lsen
   EXTERNAL tsdsm, tsdspc, tsespc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get precip and evap dsns and names from time series directory

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PCPDSN - precip data set numbers
   !     EVPDSN - evap data set numbers
   !     PCPNAM - precip names
   !     EVPNAM - evap names

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   lcon(1) = "PRCP    "
   lcon(2) = "EVAP    "
   lsen = "OBSERVED"
   lloc = "        "
   DO i = 1, 5
      Pcpdsn(i) = 0
      Evpdsn(i) = 0
      Pcpnam(i) = " "
      Evpnam(i) = " "
   END DO

   !     set search criteria
   CALL tsespc(lsen, lloc, lcon(1))
   !     look for matching data sets
   ldsn = 0
   itmp = 0
   Loop_1_1: DO
      ldsn = ldsn + 1
      CALL tsdsm(ldsn)
      IF (ldsn > 0) THEN
         !         found a precip data set
         itmp = itmp + 1
         Pcpdsn(itmp) = ldsn
         CALL tsdspc(ldsn, lsen, Pcpnam(itmp), lcon(1), tu, ts, sdate, edate, grpsiz)
      END IF
      IF (itmp >= 5 .OR. ldsn == 0) THEN

         !     set search criteria
         CALL tsespc(lsen, lloc, lcon(2))
         !     look for matching data sets
         ldsn = 0
         itmp = 0
         DO
            ldsn = ldsn + 1
            CALL tsdsm(ldsn)
            IF (ldsn > 0) THEN
               !         found an evap data set
               itmp = itmp + 1
               Evpdsn(itmp) = ldsn
               CALL tsdspc(ldsn, lsen, Evpnam(itmp), lcon(1), tu, ts, sdate, edate, grpsiz)
            END IF
            IF (itmp >= 5 .OR. ldsn == 0) EXIT Loop_1_1
         END DO
      END IF
   END DO Loop_1_1

END SUBROUTINE getmet


SUBROUTINE puthsp(Smxrch, Dates, Nrch, Rchchr, Ucides, Rchlen, Metseg, Numnet, Rchnet, Landac, &
      & Anawdm, Rchini, Impacr, Nimp, Implid, Rchrid, Nper, Perlid, Rchslo)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Smxrch
   INTEGER, DIMENSION(6) :: Dates
   INTEGER :: Nrch
   CHARACTER(8), DIMENSION(Smxrch) :: Rchchr
   CHARACTER(78) :: Ucides
   REAL, DIMENSION(Smxrch) :: Rchlen
   INTEGER, INTENT(IN), DIMENSION(Smxrch, 3) :: Metseg
   INTEGER :: Numnet
   INTEGER, INTENT(INOUT), DIMENSION(7 * Smxrch, 2) :: Rchnet
   REAL, INTENT(IN), DIMENSION(50, Smxrch) :: Landac
   INTEGER, DIMENSION(Smxrch) :: Anawdm
   REAL, DIMENSION(Smxrch) :: Rchini
   REAL, INTENT(IN), DIMENSION(20, Smxrch) :: Impacr
   INTEGER, INTENT(IN) :: Nimp
   INTEGER, DIMENSION(Smxrch) :: Implid
   INTEGER, DIMENSION(Smxrch) :: Rchrid
   INTEGER, INTENT(IN) :: Nper
   INTEGER, DIMENSION(Smxrch) :: Perlid
   REAL, INTENT(IN), DIMENSION(Smxrch) :: Rchslo
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(80) :: ctxt
   INTEGER :: i, i0, idno, idum, im1, ipos, itmp, j, k
   CHARACTER(8) :: itmnam
   REAL, DIMENSION(50) :: rval
   INTEGER, DIMENSION(50, 2) :: tmpseg
   EXTERNAL carvar, hput, hputc, hputca, hputia, hputra, intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put hspf data from scenario generator

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SMXRCH - maximum number of reaches
   !     DATES  - array of starting/ending dates
   !     NRCH   - number of reaches
   !     RCHCHR - reach names
   !     UCIDES - uci file description
   !     RCHLEN - length of each reach
   !     METSEG - associated met segment for each reach
   !     NUMNET - number of reach to reach network entries
   !     RCHNET - reach to reach source/target pairs
   !     LANDAC - number of acres from each perlnd to each reach
   !     ANAWDM - wdm data set number for each reach
   !     RCHINI - initial volume in each reach
   !     IMPACR - number of acres from each implnd to each reach
   !     NIMP   - number of impervious land segments
   !     RCHRID - ids of each reach
   !     IMPLID - ids of each implnd
   !     NPER   - number of perlnds
   !     PERLID - ids of each perlnd
   !     RCHSLO - slope of each reach

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   im1 = -1

   !     put uci file description to global block
   itmnam = "UCIDESCR"
   idno = 0
   CALL hputc(itmnam, idno, Ucides)

   !     put start and end dates to global block
   j = 5
   ipos = -4
   DO i = 1, 6
      ipos = ipos + 5
      CALL intchr(Dates(i), j, i0, k, cstr1(ipos))
   END DO
   i = 30
   CALL carvar(i, cstr1, i, ctxt)
   itmnam = "SEDATES "
   idno = 0
   CALL hputc(itmnam, idno, ctxt)

   !     put rchres names
   itmnam = "RCHNAMES"
   CALL hputca(itmnam, Nrch, Rchrid, Rchchr)

   !     put rchres lengths
   itmnam = "RCHLEN  "
   CALL hputra(itmnam, Nrch, Rchrid, idum, Rchlen)

   !     put rchres slopes
   itmnam = "RCHSLO  "
   !     convert slope to drop
   DO i = 1, Nrch
      rval(i) = Rchslo(i) * Rchlen(i)
   END DO
   CALL hputra(itmnam, Nrch, Rchrid, idum, rval)

   !     put rchres initial volumes
   itmnam = "RCHVOL  "
   CALL hputra(itmnam, Nrch, Rchrid, idum, Rchini)

   !     put output wdm data set numbers to ext-targets block
   itmnam = "ANAWDM  "
   !     delete all current reach to wdm records
   CALL hput(itmnam, idum, idum, im1, ctxt)
   !     add a new reach to wdm record for each
   CALL hputia(itmnam, Nrch, Rchrid, Anawdm)

   !     put array of land acreages to each reach
   itmnam = "LANDAC  "
   !     delete all current perlnd to reach records
   CALL hput(itmnam, idum, idum, im1, ctxt)
   !     for each perlnd, put array of land acreage to each reach
   DO i = 1, Nper
      DO j = 1, Nrch
         rval(j) = Landac(i, j) / 12
      END DO
      CALL hputra(itmnam, Nrch, Rchrid, Perlid(i), rval)
   END DO

   !     put array of implnd acreages to each reach
   itmnam = "IMPACR  "
   !     delete all current implnd to reach records
   CALL hput(itmnam, idum, idum, im1, ctxt)
   !     for each implnd, fill array of acreage to each reach
   DO i = 1, Nimp
      DO j = 1, Nrch
         rval(j) = Impacr(i, j) / 12
      END DO
      CALL hputra(itmnam, Nrch, Rchrid, Implid(i), rval)
   END DO

   !     put network reach to reach connections
   itmnam = "NUMR2R  "
   idno = 0
   !     delete all current reach to reach records
   CALL hput(itmnam, idum, idum, im1, ctxt)
   !     need to convert reach sequence numbers to reach ids
   DO i = 1, Numnet
      Rchnet(i, 1) = Rchrid(Rchnet(i, 1))
      Rchnet(i, 2) = Rchrid(Rchnet(i, 2))
   END DO
   !     add a new reach to reach record where desired
   itmnam = "R2RSRC  "
   CALL hputia(itmnam, Numnet, Rchnet(1, 2), Rchnet(1, 1))

   !     put ext-sources records for prec or evap into a reach
   itmnam = "PRECEVAP"
   !     delete all current wdm to reach records
   CALL hput(itmnam, idum, idum, im1, ctxt)
   !     build temp array of data set numbers and reach ids to put
   itmp = 0
   DO i = 1, Nrch
      IF (Metseg(i, 3) == 1 .OR. Metseg(i, 3) == 3) THEN
         !         want a precip record here
         itmp = itmp + 1
         tmpseg(itmp, 1) = Metseg(i, 1)
         tmpseg(itmp, 2) = Rchrid(i)
      END IF
   END DO
   itmnam = "WDMPREC "
   !     add a new wdm to reach record where desired for precip
   CALL hputia(itmnam, itmp, tmpseg(1, 1), tmpseg(1, 2))
   !     build temp array of data set numbers and reach ids to put
   itmp = 0
   DO i = 1, Nrch
      IF (Metseg(i, 3) == 2 .OR. Metseg(i, 3) == 3) THEN
         !         want an evap record here
         itmp = itmp + 1
         tmpseg(itmp, 1) = Metseg(i, 2)
         tmpseg(itmp, 2) = Rchrid(i)
      END IF
   END DO
   itmnam = "WDMEVAP "
   !     add a new wdm to reach record where desired for evap
   CALL hputia(itmnam, itmp, tmpseg(1, 1), tmpseg(1, 2))

END SUBROUTINE puthsp
