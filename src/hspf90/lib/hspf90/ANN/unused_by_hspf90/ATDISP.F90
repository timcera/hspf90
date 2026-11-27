!

SUBROUTINE prwmlv(Messfl, Wdmsfl, Dsnbmx, Dsncnt, Dsnbuf)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnbmx
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN), DIMENSION(Dsnbmx) :: Dsnbuf
   !
   ! Local variable declarations
   !
   INTEGER :: begend, buflen, cnum, delfg, err, flines, fullfg, funit, i, i0, i1, i78, ilen, inum, &
         & iret, j, k, knt, left, lknt, lort, maxatr, olen, pnt, resp, sclu, sgrp, slines, torf
   CHARACTER(1), DIMENSION(1) :: blnk, dash
   INTEGER, DIMENSION(3, 3) :: cval
   INTEGER, DIMENSION(40) :: dpla, saind, salng, sapnt, satyp, sawid, sgfd
   REAL(KIND=REAL64) :: dval
   CHARACTER(1), DIMENSION(250, 5) :: head
   INTEGER, DIMENSION(3) :: ival
   REAL :: rval
   CHARACTER(1), DIMENSION(6, 40) :: sanam
   CHARACTER(1), DIMENSION(118) :: tbuff
   CHARACTER(1), DIMENSION(120) :: txt
   EXTERNAL chrchr, ctrstr, lensat, prntxi, prntxt, qfclos, qfopen, qrescz, qresp, tbaadd, tbadef, &
         & tbaexc, tbalis, tbalst, tbaout, wmsgtt, zgtret, zipc, zipi, zquiet, zstadq, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine is used to view WDM dataset attributes.  The user
   !     is asked to specify a set of attributes to be output, and the
   !     dataset numbers to be used.  Output may be in either List or Table
   !     form and can be output to the CRT or a print file up to 132
   !     characters wide, or a flat file up to 250 charcters wide.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     DSNBMX - maximum size of DSN array
   !     DSNCNT - count of attributes to table
   !     DSNBUF - array of DSNCNT dataset numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i78 = 78
   blnk(1) = " "
   dash(1) = "-"
   sclu = 23
   maxatr = 40
   lort = 1
   torf = 1
   funit = 0
   slines = 16
   flines = 50
   buflen = 78
   fullfg = 0
   i = 250
   CALL zipc(i, blnk, head(1, 1))

   i = 5
   CALL zipi(maxatr, i, sgfd)
   i = 0
   CALL zipi(maxatr, i, dpla)

   !     start with no attributes being tabled
   knt = 0
   lknt = 0
   !     always have space for data-set numbers
   pnt = 6
   !     start with no period of record
   begend = 0
   !     show initial state in Status window
   CALL tbalst(Messfl, sclu, buflen, maxatr, knt, pnt, lort, begend, saind, sanam, salng, satyp)

   !       do main attribute table menu
   100 sgrp = 11
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         init to table defaults
      sgrp = 13
      CALL tbadef(Messfl, sclu, sgrp, maxatr, knt, pnt, begend, saind, sanam, salng, satyp, sgfd, &
            & dpla)
      !         don't use full set when using standard
      fullfg = 0
      GOTO 200
   CASE (3)

      !         include full set of attributes available
      IF (lort == 1) THEN
         !           listing attributes, ok to use full set
         knt = 1
         saind(1) = 0
         fullfg = 1
      ELSE
         !           cant use full set when tabling attributes
         sgrp = 30
         CALL prntxt(Messfl, sclu, sgrp)
         fullfg = 0
      END IF
      GOTO 200
   CASE (4)

      !         include the beginning and ending dates
      IF (begend == 0) THEN
         !           currently not doing dates, include them now
         IF (pnt + 22 > buflen .AND. lort == 2) THEN
            !             output width exceeded by selected attributes
            sgrp = 15
            CALL prntxt(Messfl, sclu, sgrp)
            !             dont add dates
            begend = 0
         ELSE
            !             room to add dates
            begend = 1
            !             adjust characters used
            pnt = pnt + 22
            !             make sure Status gets updated
            lknt = knt + 1
         END IF
         IF (pnt + 20 >= buflen .AND. pnt <= buflen .AND. lort == 2) THEN
            !             approaching end of output buffer
            sgrp = 17
            left = buflen - pnt + 1
            CALL prntxi(Messfl, sclu, sgrp, left)
         END IF
      END IF
      GOTO 200
   CASE (5)

      !         add attributes to be tabled
      CALL tbaadd(Messfl, sclu, buflen, maxatr, begend, lort, knt, pnt, saind, sanam, salng, &
            & satyp, sgfd, dpla)
      !         wont need to update Status, done in TBAADD
      lknt = knt
      GOTO 200
   CASE (6)

      !         remove attributes to be tabled
      CALL tbaexc(Messfl, sclu, maxatr, buflen, lort, knt, pnt, begend, saind, sanam, salng, &
            & satyp, sgfd, dpla)
      !         wont need to update Status, done in TBAEXC
      lknt = knt
      GOTO 200
   CASE (7)

      !         execute specified viewing of attributes
      IF (lort/=1) THEN
         !           table attributes for datasets, initialize headers
         i = 250
         CALL zipc(i, blnk, head(1, 2))
         CALL zipc(i, blnk, head(1, 3))
         CALL zipc(i, blnk, head(1, 4))
         !           start filling header buffers
         sgrp = 18
         olen = 120
         CALL wmsgtt(Messfl, sclu, sgrp, i1, olen, txt, j)
         IF (begend == 1) THEN
            !             header includes DSN and data begin and end date
            k = 3
            pnt = 29
            i = 29
         ELSE
            !             header includes DSN
            k = 2
            pnt = 7
            i = 7
         END IF
         DO j = 1, k
            CALL chrchr(i, txt(31 * (j - 1) + 1), head(1, j + 1))
         END DO

         IF (knt > 0) THEN
            !             add header for default attributes
            DO k = 1, knt
               CALL lensat(satyp(k), saind(k), salng(k), sawid(k))
               sapnt(k) = pnt
               j = 6
               CALL chrchr(j, sanam(1, k), head(pnt, 2))
               IF (satyp(k) < 3) CALL ctrstr(sawid(k), head(pnt, 2))
               CALL zipc(sawid(k), dash, head(pnt, 3))
               pnt = pnt + sawid(k) + 2
            END DO
         END IF
         CALL tbaout(Wdmsfl, funit, torf, buflen, begend, maxatr, slines, flines, head, knt, &
               & Dsncnt, Dsnbuf, saind, satyp, salng, sawid, sapnt, sgfd, dpla)
         !           list attributes for datasets
      ELSE IF (knt > 0 .OR. begend == 1) THEN
         !             something to list
         CALL tbalis(Messfl, sclu, Wdmsfl, Dsncnt, Dsnbuf, fullfg, knt, maxatr, begend, saind, &
               & torf, funit, head, slines, flines)
      END IF
      GOTO 200
   CASE (8)

      !         all done, clear out Status
      CALL zipc(i78, blnk, head)
      DO i = 1, 4
         CALL zstadq(i, head, i0)
      END DO
      !         remove Status window
      CALL zquiet
      !         make sure status window is not update w/code below
      lknt = knt
      GOTO 200
   END SELECT

   !         get output options and open file if needed
   !         allow previous
   i = 4
   CALL zstcma(i, i1)
   Loop_1_1: DO
      inum = 3
      cnum = 3
      CALL zipi(3 * cnum, i1, cval)
      cval(1, 1) = lort
      cval(2, 1) = torf
      ival(1) = buflen
      ival(2) = slines
      ival(3) = flines
      ilen = 118
      CALL zipc(ilen, blnk, tbuff)
      CALL chrchr(i78, head, tbuff(41))
      !           get user specifications
      sgrp = 24
      CALL qrescz(Messfl, sclu, sgrp, inum, i1, i1, cnum, i1, i1, ilen, ival, rval, dval, cval, &
            & tbuff)
      !           get user exit command value
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !             user wants to continue
         !               need to show change in Status window
         IF (lort/=cval(1, 1)) lknt = knt + 1
         lort = cval(1, 1)
         torf = cval(2, 1)
         !               need to show change in Status window
         IF (buflen/=ival(1)) lknt = knt + 1
         buflen = ival(1)
         IF (lort == 2 .AND. fullfg == 1) THEN
            !               can't table full set of attributes, reset to no attributes
            sgrp = 29
            CALL prntxt(Messfl, sclu, sgrp)
            CALL zgtret(iret)
            knt = 0
            pnt = 6 + 22 * begend
         END IF
         IF (torf/=2 .AND. buflen > 78 .AND. iret == 1) THEN
            !               output to screen and characters/line is too long
            sgrp = 27
            CALL prntxt(Messfl, sclu, sgrp)
            !               get user exit command value
            CALL zgtret(iret)
            !               reset characters/line to max on screen
            buflen = 78
         END IF
         IF (iret == 1) THEN
            !               continue
            slines = ival(2)
            flines = ival(3)
            IF (torf > 1) THEN
               !                 file output, open file and get unit number
               IF (funit > 0) THEN
                  !                   one file already open, close it before opening another
                  delfg = 0
                  CALL qfclos(funit, delfg)
               END IF
               sgrp = 25
               CALL qfopen(Messfl, sclu, sgrp, funit, err)
               !                 get user exit command value
               CALL zgtret(iret)
               IF (iret == 1 .AND. err/=0) THEN
                  !                   user trying to continue, but could not open output file
                  sgrp = 26
                  CALL prntxt(Messfl, sclu, sgrp)
               ELSE IF (iret == 1) THEN
                  !                   all ok, put header in place
                  CALL chrchr(i78, tbuff(41), head(1, 1))
               END IF
            END IF
         END IF
      ELSE
         !             back to main Table menu
         iret = 1
      END IF
      IF (iret/=2) THEN
         !         turn off previous
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !       may need to update Status window
   200 IF (knt/=lknt) THEN
      !         show what is to be tabled
      CALL tbalst(Messfl, sclu, buflen, maxatr, knt, pnt, lort, begend, saind, sanam, salng, &
            & satyp)
      lknt = knt
   END IF

   IF (resp/=8) GOTO 100

   IF (torf > 1) THEN
      !       close output file
      delfg = 0
      CALL qfclos(funit, delfg)
   END IF

END SUBROUTINE prwmlv


SUBROUTINE tbadef(Messfl, Sclu, Sgrp, Maxatr, Knt, Pnt, Begend, Saind, Sanam, Salng, Satyp, Sgfd, &
      & Dpla)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxatr
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(OUT) :: Knt
   INTEGER, INTENT(OUT) :: Pnt
   INTEGER, INTENT(OUT) :: Begend
   INTEGER, INTENT(OUT), DIMENSION(Maxatr) :: Saind
   CHARACTER(1), INTENT(OUT), DIMENSION(6, Maxatr) :: Sanam
   INTEGER, INTENT(OUT), DIMENSION(Maxatr) :: Salng
   INTEGER, INTENT(OUT), DIMENSION(Maxatr) :: Satyp
   INTEGER, INTENT(OUT), DIMENSION(Maxatr) :: Sgfd
   INTEGER, INTENT(OUT), DIMENSION(Maxatr) :: Dpla
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: chrint
   INTEGER :: cont, i, i6, init, j, olen
   CHARACTER(1), DIMENSION(120) :: txt
   EXTERNAL chrchr, wmsgtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set default attributes to be tabled.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     SGRP   - group in cluster to read default attributes from
   !     MAXATR - maximum number of attributes permitted
   !     KNT    - number of attributes selected
   !     PNT    - current number of characters per line
   !     BEGEND - indicator flag for data begin and end dates
   !              1 - output dates
   !              2 - do not output dates
   !     SAIND  - search attribute index numbers
   !     SANAM  - search attribute name
   !     SALNG  - search attribute length, in words
   !     SATYP  - search attribute types
   !              1 - integer
   !              2 - real
   !              3 - character
   !     SGFD   - number of significant digits for real search attribute
   !     DPLA   - number of decimal places for real search attribute

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i6 = 6
   init = 1
   olen = 120
   CALL wmsgtt(Messfl, Sclu, Sgrp, init, olen, txt, cont)
   Knt = chrint(i6, txt)
   init = 0
   DO i = 1, Knt
      olen = 120
      CALL wmsgtt(Messfl, Sclu, Sgrp, init, olen, txt, cont)
      CALL chrchr(i6, txt, Sanam(1, i))
      j = 5
      Saind(i) = chrint(j, txt(7))
      Salng(i) = chrint(j, txt(12))
      Satyp(i) = chrint(j, txt(17))
      Sgfd(i) = chrint(j, txt(22))
      Dpla(i) = chrint(j, txt(27))
   END DO
   !     include the beginning and ending dates
   Begend = 1
   !     set current character point
   Pnt = 81

END SUBROUTINE tbadef


SUBROUTINE tbaadd(Messfl, Sclu, Buflen, Maxatr, Begend, Lort, Knt, Pnt, Saind, Sanam, Salng, &
      & Satyp, Sgfd, Dpla)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxatr
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Buflen
   INTEGER, INTENT(IN) :: Begend
   INTEGER, INTENT(IN) :: Lort
   INTEGER, INTENT(INOUT) :: Knt
   INTEGER, INTENT(INOUT) :: Pnt
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Saind
   CHARACTER(1), INTENT(INOUT), DIMENSION(6, Maxatr) :: Sanam
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Salng
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Satyp
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Sgfd
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Dpla
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3) :: cval
   INTEGER :: donfg, i, i0, i1, inum, iret, left, lsawid, sgrp
   INTEGER, DIMENSION(2) :: ival
   REAL :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff
   EXTERNAL lensat, prntxi, prntxt, qrespm, tbalst, wdsagx, zgtret, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify attributes to be added to the table.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     BUFLEN - width of output buffer
   !     MAXATR - maxiumu number of attributes permitted
   !     BEGEND - indicator flag for data begin and end dates
   !              0 - do not output dates
   !              1 - output dates
   !     LORT   - List or Table flag,
   !              1 - List attributes
   !              2 - Table attributes
   !     KNT    - number of attributes selected
   !     PNT    - current number of characters per line
   !     SAIND  - search attribute index numbers
   !     SANAM  - search attribute name
   !     SALNG  - search attribute length, in words
   !     SATYP  - search attribute types
   !              1 - integer
   !              2 - real
   !              3 - character
   !     SGFD   - number of significant digits for real search attribute
   !     DPLA   - number of decimal places for real search attribute

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     allow previous
   i = 4
   CALL zstcma(i, i1)
   Loop_1_1: DO

      !       get search attribute and info
      Knt = Knt + 1
      CALL wdsagx(Messfl, Saind(Knt), Sanam(1, Knt), Satyp(Knt), Salng(Knt), donfg)
      !       get user exit command value
      CALL zgtret(iret)
      IF (donfg/=0 .OR. iret/=1) THEN
         !         finished getting attributes
         donfg = 1
         Knt = Knt - 1
         !         user specified another attribute to Add to table
      ELSE IF (Saind(Knt) == 39) THEN
         !           ALL specified, can't table ALL attributes
         sgrp = 12
         CALL prntxt(Messfl, Sclu, sgrp)
         !           dont add this selection
         Knt = Knt - 1
      ELSE
         !           determine output width and buffer position
         CALL lensat(Satyp(Knt), Saind(Knt), Salng(Knt), lsawid)
         IF (Pnt + lsawid - 1 > Buflen .AND. Lort == 2) THEN
            !             output width exceeded by selected attributes
            sgrp = 15
            CALL prntxt(Messfl, Sclu, sgrp)
            !             dont add this selection
            Knt = Knt - 1
            iret = 2
         END IF
         IF (iret == 1) THEN
            !             attribute added to list
            IF (Satyp(Knt) == 2) THEN
               !               real attribute, get significant figures and decimal places
               inum = 2
               ival(1) = Sgfd(Knt)
               ival(2) = Dpla(Knt)
               sgrp = 16
               CALL qrespm(Messfl, Sclu, sgrp, inum, i1, i1, ival, rval, cval, tbuff)
               CALL zgtret(iret)
               IF (iret == 1) THEN
                  Sgfd(Knt) = ival(1)
                  Dpla(Knt) = ival(2)
               ELSE
                  !                 back to specify attribute, dont count this one
                  Knt = Knt - 1
               END IF
            ELSE
               !               continue processing attribute
               iret = 1
            END IF
            IF (iret == 1) THEN
               !               user wants to continue
               Pnt = Pnt + lsawid + 2
               !               show current attributes being tabled in Status
               CALL tbalst(Messfl, Sclu, Buflen, Maxatr, Knt, Pnt, Lort, Begend, Saind, Sanam, &
                     & Salng, Satyp)
               IF (Pnt + 20 >= Buflen .AND. Lort == 2) THEN
                  !                 approaching end of output buffer
                  sgrp = 17
                  left = Buflen - Pnt + 3
                  CALL prntxi(Messfl, Sclu, sgrp, left)
               END IF
            END IF
         END IF
      END IF
      IF (donfg/=0 .OR. Knt >= Maxatr) THEN

         !     turn off previous
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE tbaadd


SUBROUTINE tbaexc(Messfl, Sclu, Maxatr, Buflen, Lort, Knt, Pnt, Begend, Saind, Sanam, Salng, &
      & Satyp, Sgfd, Dpla)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxatr
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Buflen
   INTEGER, INTENT(IN) :: Lort
   INTEGER, INTENT(INOUT) :: Knt
   INTEGER, INTENT(INOUT) :: Pnt
   INTEGER, INTENT(INOUT) :: Begend
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Saind
   CHARACTER(1), INTENT(INOUT), DIMENSION(6, Maxatr) :: Sanam
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Salng
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Satyp
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Sgfd
   INTEGER, INTENT(INOUT), DIMENSION(Maxatr) :: Dpla
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: donfg, i, i0, i1, i6, iret, lknt, lsawid, sgrp, tsaind, tsalng, tsatyp
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(1), DIMENSION(6) :: tsanam
   EXTERNAL chrchr, lensat, prntxt, tbalst, wdsagx, zgtret, zipc, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify attributes to exclude from the table.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     MAXATR - maxiumu number of attributes permitted
   !     BUFLEN - width of output buffer
   !     LORT   - List or Table flag,
   !              1 - List attributes
   !              2 - Table attributes
   !     KNT    - number of attributes selected
   !     PNT    - current number of characters per line
   !     BEGEND - indicator flag for data begin and end dates
   !              0 - do not output dates
   !              1 - output dates
   !     SAIND  - search attribute index numbers
   !     SANAM  - search attribute name
   !     SALNG  - search attribute length, in words
   !     SATYP  - search attribute types
   !              1 - integer
   !              2 - real
   !              3 - character
   !     SGFD   - number of significant digits for real search attribute
   !     DPLA   - number of decimal places for real search attribute

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i6 = 6
   blnk(1) = " "

   !     remove attributes from table
   IF (Knt > 0 .OR. Begend == 1) THEN
      !       attributes (or dates) to remove, allow previous
      i = 4
      CALL zstcma(i, i1)
      Loop_1_2: DO

         !         get attribute user wants to remove
         CALL wdsagx(Messfl, tsaind, tsanam, tsatyp, tsalng, donfg)
         !         get user exit command value
         CALL zgtret(iret)
         IF (iret == 1 .AND. donfg == 0) THEN
            !           user wants to continue
            IF (tsaind == 39) THEN
               !             ALL specified, clear current attributes to table
               i = 5
               CALL zipi(Maxatr, i, Sgfd)
               i = 0
               CALL zipi(Maxatr, i, Dpla)
               Knt = 0
               Pnt = 6
               Begend = 0
               !             exit exclude loop as nothing left to exclude
               donfg = 1
            ELSE IF (Knt > 0) THEN
               !             standard attribute, see if it is being tabled
               lknt = 0
               Loop_2_1: DO
                  lknt = lknt + 1
                  i = strfnd(i6, Sanam(1, lknt), i6, tsanam)
                  IF (i > 0) THEN
                     !                 names match, remove this one
                     CALL lensat(Satyp(lknt), Saind(lknt), Salng(lknt), lsawid)
                     !                 adjust character point
                     Pnt = Pnt - lsawid - 2
                     IF (lknt < Knt) THEN
                        !                   need to reposition attributes
                        DO i = lknt, Knt - 1
                           CALL chrchr(i6, Sanam(1, i + 1), Sanam(1, i))
                           Saind(i) = Saind(i + 1)
                           Satyp(i) = Satyp(i + 1)
                           Salng(i) = Salng(i + 1)
                           Sgfd(i) = Sgfd(i + 1)
                           Dpla(i) = Dpla(i + 1)
                        END DO
                     END IF
                     !                 now remove last one
                     CALL zipc(i6, blnk, Sanam(1, Knt))
                     Knt = Knt - 1
                     !                 now exit loop
                     lknt = Knt
                  END IF
                  IF (lknt >= Knt) EXIT Loop_2_1
               END DO Loop_2_1
            END IF
            !           show current attributes being tabled in Status
            CALL tbalst(Messfl, Sclu, Buflen, Maxatr, Knt, Pnt, Lort, Begend, Saind, Sanam, Salng, &
                  & Satyp)
         ELSE
            !           back to main Contents menu
            donfg = 1
         END IF
         IF (donfg/=0) THEN
            !       turn off previous
            i = 4
            CALL zstcma(i, i0)
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   ELSE
      !       no attributes selected to table to be removed
      sgrp = 20
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE tbaexc


SUBROUTINE tbalst(Messfl, Sclu, Buflen, Maxatr, Knt, Pnt, Lort, Begend, Saind, Sanam, Salng, &
      & Satyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxatr
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Buflen
   INTEGER, INTENT(IN) :: Knt
   INTEGER, INTENT(IN) :: Pnt
   INTEGER, INTENT(IN) :: Lort
   INTEGER, INTENT(IN) :: Begend
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Saind
   CHARACTER(1), INTENT(IN), DIMENSION(6, Maxatr) :: Sanam
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Salng
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Satyp
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: i, i0, i1, i2, i6, i78, ilin, ipos, j, left, lsawid, sgrp
   CHARACTER(1), DIMENSION(78) :: stbuf1
   CHARACTER(78) :: stbuff
   EXTERNAL chrchr, chrdel, gettxt, intchr, lensat, zipc, zstadq
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Display list of attributes to be tabled in Status window.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     BUFLEN - width of output buffer
   !     MAXATR - maxiumu number of attributes permitted
   !     KNT    - number of attributes selected
   !     PNT    - current number of characters per line
   !     LORT   - List or Table flag,
   !              1 - List attributes
   !              2 - Table attributes
   !     BEGEND - indicator flag for data begin and end dates
   !              1 - output dates
   !              2 - do not output dates
   !     SAIND  - search attribute index numbers
   !     SANAM  - search attribute name
   !     SALNG  - search attribute length, in words
   !     SATYP  - search attribute types
   !              1 - integer
   !              2 - real
   !              3 - character

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(stbuf1, stbuff)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i6 = 6
   i78 = 78
   blnk(1) = " "

   !     list attributes to table
   IF (Knt > 0 .OR. Begend == 1) THEN
      !       attributes (or dates) to list, get header text for Status window
      i = 78
      sgrp = 21
      CALL gettxt(Messfl, Sclu, sgrp, i, stbuf1)
      IF (Lort == 2) THEN
         !         tabling attributes, show number of available characters left
         left = Buflen - Pnt + 3
         !         put number of available characters in text
         i = 3
         CALL intchr(left, i, i1, j, stbuf1(22))
         IF (j < 3) THEN
            !           remove extra blanks
            ipos = 22 + j
            DO i = 1, 3 - j
               CALL chrdel(i78, ipos, stbuf1)
            END DO
         END IF
      ELSE
         !         listing attributes, omit available characters text
         i = 29
         CALL zipc(i, blnk, stbuf1(19))
         stbuf1(19) = ":"
      END IF
      !       put header in status buffer, dont display
      CALL zstadq(i1, stbuff, i0)

      IF (Begend == 1) THEN
         !         period of record being tabled, get text for buffer
         sgrp = 23
         i = 78
         CALL gettxt(Messfl, Sclu, sgrp, i, stbuf1)
         IF (Lort == 1) THEN
            !           listing attributes, don't need size info
            ipos = 6
            stbuf1(ipos) = ","
            i = 4
            CALL zipc(i, blnk, stbuf1(7))
         ELSE
            !           tabling attributes, keep size info
            ipos = 10
         END IF
         !           nothing else in table, remove comma
         IF (Knt == 0) stbuf1(ipos) = " "
         !         account for space used by 'Period' text
         ipos = ipos + 2
      ELSE
         !         init status buffer
         stbuff = " "
         ipos = 1
      END IF
      ilin = 2
      IF (Knt > 0) THEN
         !         put attributes into status buffer
         IF (Saind(1) > 0) THEN
            !           list attributes by name
            DO i = 1, Knt
               !             put each attribute being tabled into status buffer
               IF (ipos + 11 > 78) THEN
                  !               no room for this attribute, output this line to status buffer
                  IF (i == Knt) THEN
                     !                 last attribute, put in status buffer and display it
                     j = 1
                  ELSE
                     !                 more lines to come, put in status buffer, but dont display it
                     j = 0
                  END IF
                  CALL zstadq(ilin, stbuff, j)
                  ilin = ilin + 1
                  ipos = 1
                  !               reinit status buffer
                  stbuff = " "
               END IF
               !             start with name
               CALL chrchr(i6, Sanam(1, i), stbuf1(ipos))
               IF (Lort == 1) THEN
                  !               listing attributes, no need for showing width
                  j = -1
               ELSE
                  !               tabling attributes, show width
                  CALL lensat(Satyp(i), Saind(i), Salng(i), lsawid)
                  CALL intchr(lsawid, i2, i0, j, stbuf1(ipos + 7))
               END IF
               !               more to come, add comma
               IF (i < Knt) stbuf1(ipos + 7 + j) = ","
               ipos = ipos + 9 + j
            END DO
         ELSE
            !           using full set of attributes
            sgrp = 28
            i = 78 - ipos
            CALL gettxt(Messfl, Sclu, sgrp, i, stbuf1(ipos))
            !           make sure line gets into status buffer
            ipos = ipos + 1
         END IF
      END IF

      !         last line not yet put into status buffer
      IF (ipos > 1) CALL zstadq(ilin, stbuff, i1)
   ELSE
      !       no attributes to list, clear any old text in lines 2 through 4
      stbuff = " "
      DO i = 2, 4
         CALL zstadq(i, stbuff, i0)
      END DO
      !       get no attributes to table message
      i = 78
      sgrp = 22
      CALL gettxt(Messfl, Sclu, sgrp, i, stbuf1)
      IF (Lort == 2) THEN
         !         tabling attributes, show number of available characters left
         left = Buflen - Pnt + 3
         !         put number of available characters in text
         i = 3
         CALL intchr(left, i, i1, j, stbuf1(40))
         IF (j < 3) THEN
            !           remove extra blanks
            ipos = 40 + j
            DO i = 1, 3 - j
               CALL chrdel(i78, ipos, stbuf1)
            END DO
         END IF
      ELSE
         !         listing attributes, omit available characters text
         i = 29
         CALL zipc(i, blnk, stbuf1(37))
         stbuf1(37) = "."
      END IF
      !       put no attributes message in Status window
      CALL zstadq(i1, stbuff, i1)
   END IF

END SUBROUTINE tbalst


SUBROUTINE lensat(Type, Index, Length, Width)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Type
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN) :: Length
   INTEGER, INTENT(OUT) :: Width
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the output width to allow for a search
   !     attribute.  A width of zero is returned for an invalid search
   !     type.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TYPE   - search attribute type
   !              1 - integer
   !              2 - real
   !              3 - character
   !     INDEX  - search attribute index number
   !     LENGTH - word length or search attribute
   !     WIDTH  - maximum number or spaces required to print value

   !     + + + END SPECIFICATIONS + + +

   IF (Type == 1) THEN
      !       integer attribute
      IF ((Index >= 5 .AND. Index <= 42) .OR. Index >= 56) THEN
         !         output width is <= 5
         Width = 6
      ELSE IF (Index == 50 .OR. Index == 52 .OR. Index == 53) THEN
         !         attribute is a date
         Width = 19
      ELSE
         !         default attribute width
         Width = 8
      END IF
   ELSE IF (Type == 2) THEN
      !       real attribute, default width
      Width = 10
   ELSE IF (Type == 3) THEN
      !       character attribute, use actual width, minimum = 6
      Width = Length
      !         minimum width
      IF (Width < 6) Width = 6
   ELSE
      !       invalid attribute type
      Width = 0
   END IF

END SUBROUTINE lensat


SUBROUTINE tbaout(Wdmsfl, Funit, Torf, Buflen, Begend, Maxatr, Slines, Flines, Head, Knt, Dsncnt, &
      & Dsnbuf, Saind, Satyp, Salng, Sawid, Sapnt, Sgfd, Dpla)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxatr
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Funit
   INTEGER, INTENT(IN) :: Torf
   INTEGER, INTENT(IN) :: Buflen
   INTEGER, INTENT(IN) :: Begend
   INTEGER, INTENT(IN) :: Slines
   INTEGER, INTENT(IN) :: Flines
   CHARACTER(1), INTENT(INOUT), DIMENSION(250, 5) :: Head
   INTEGER, INTENT(IN) :: Knt
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsnbuf
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Saind
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Satyp
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Salng
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Sawid
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Sapnt
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Sgfd
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Dpla
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   INTEGER :: drec, fkount, i, iret, iscr, j, k, ol, retc, skount
   INTEGER, DIMENSION(6) :: fnsh, strt
   INTEGER, SAVE :: gpflg, i0, i1, jr
   CHARACTER(1), DIMENSION(80) :: savalc
   INTEGER, DIMENSION(1) :: savali
   REAL, DIMENSION(1) :: savalr
   CHARACTER(14) :: wndnam
   EXTERNAL chrchr, datchr, decchx, intchr, prtstr, wdbsgc, wdbsgi, wdbsgr, wtfndt, zbldwr, &
         & zgtret, zipc, zstcma, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Output in table format a list of given attributes
   !     for the datasets found in the data-set number buffer.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     FUNIT  - Fortran unit number of output table
   !     TORF   - indicator flag for output destination
   !              1 - terminal
   !              2 - flat file
   !              3 - both terminal and file
   !     BUFLEN - width of output table
   !     BEGEND - indicator flag for data begin and end dates
   !              1 - output dates
   !              2 - do not output dates
   !     MAXATR - maxiumum number of attributes permitted
   !     SLINES - number of lines per screen for output to terminal
   !     FLINES - number of lines per page for output to file
   !     HEAD   - output buffer containing the title and table headings
   !     KNT    - number of attributes to be output to the table
   !     DSNCNT - number of datasets in DSN buffer
   !     DSNBUF - array of datasets in buffer
   !     SAIND  - search attribute index numbers
   !     SATYP  - search attribute types
   !              1 - integer
   !              2 - real
   !              3 - character
   !     SALNG  - search attribute length, in words
   !     SAWID  - width allowed for search attribute in output table
   !     SAPNT  - starting position pointer in output buffer for table
   !     SGFD   - number of significant digits for real search attribute
   !     DPLA   - number of decimal places for real search attributes

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk, jr, gpflg, i0, i1/" ", 0, 1, 0, 1/

   !     + + + END SPECIFICATIONS + + +

   skount = 0
   fkount = 0

   !     allow previous and interrupt commands
   i = 4
   CALL zstcma(i, i1)
   i = 16
   CALL zstcma(i, i1)

   !     write out title and table headings
   IF (Torf > 1) THEN
      !       to file, skip to top of page
      WRITE(Funit, 99001)
      fkount = fkount + 3
      CALL prtstr(Funit, Buflen, Head(1, 1))
      CALL prtstr(Funit, Buflen, Head(1, 2))
      !         add BEGIN and END labels for period of record
      IF (Begend == 1) CALL prtstr(Funit, Buflen, Head(1, 4))
      CALL prtstr(Funit, Buflen, Head(1, 3))
      fkount = fkount + 2 + Begend
   END IF
   IF (Torf == 1 .OR. Torf == 3) THEN
      !       to terminal
      wndnam = "Execute (DATE)"
      CALL zwnset(wndnam)
      CALL zbldwr(Buflen, Head(1, 2), i1, -i1, i)
      !         add BEGIN and END labels for period of record
      IF (Begend == 1) CALL zbldwr(Buflen, Head(1, 4), i0, -i1, i)
      CALL zbldwr(Buflen, Head(1, 3), i0, -i1, i)
      skount = skount + 2 + Begend
   END IF

   iscr = 1
   iret = 1
   i = 0
   Loop_1_1: DO
      !       put dataset number in output buffer
      i = i + 1
      CALL zipc(Buflen, blnk, Head(1, 5))
      j = 5
      CALL intchr(Dsnbuf(i), j, jr, ol, Head(1, 5))
      IF (Begend == 1) THEN
         !         try to get begin and end dates
         CALL wtfndt(Wdmsfl, Dsnbuf(i), gpflg, drec, strt, fnsh, retc)
         IF (retc == 0) THEN
            !           add dates to output buffer
            CALL datchr(strt(1), strt(2), strt(3), ol, Head(8, 5))
            CALL datchr(fnsh(1), fnsh(2), fnsh(3), ol, Head(19, 5))
         END IF
      END IF

      IF (Knt > 0) THEN
         !         put attributes into output buffer
         DO k = 1, Knt
            !           get search attribute values
            IF (Satyp(k) == 1) THEN
               !             integer attribute
               CALL wdbsgi(Wdmsfl, Dsnbuf(i), Saind(k), Salng(k), savali, retc)
               IF (retc == 0) CALL intchr(savali(1), Sawid(k), jr, ol, Head(Sapnt(k), 5))
            ELSE IF (Satyp(k) == 2) THEN
               !             real attribute
               CALL wdbsgr(Wdmsfl, Dsnbuf(i), Saind(k), Salng(k), savalr, retc)
               IF (retc == 0) CALL decchx(savalr(1), Sawid(k), Sgfd(k), Dpla(k), Head(Sapnt(k), 5))
            ELSE IF (Satyp(k) == 3) THEN
               !             character attribute
               CALL wdbsgc(Wdmsfl, Dsnbuf(i), Saind(k), Salng(k), savalc, retc)
               IF (retc == 0) CALL chrchr(Salng(k), savalc, Head(Sapnt(k), 5))
            END IF
         END DO
      END IF
      IF (Torf > 1) THEN
         !         to file
         CALL prtstr(Funit, Buflen, Head(1, 5))
         fkount = fkount + 1
      END IF
      IF (Torf == 1 .OR. Torf == 3) THEN
         !         to terminal
         CALL zbldwr(Buflen, Head(1, 5), i0, -i1, k)
         skount = skount + 1
      END IF
      IF (skount >= Slines .OR. fkount >= Flines .OR. (i == Dsncnt .AND. Torf/=2)) THEN
         !         start new screen/page OR at very end and need to hold screen
         IF ((Torf == 1 .OR. Torf == 3) .AND. fkount < Flines) THEN
            !           terminal output and we're not here because new page to file
            !           hold screen for user
            CALL zbldwr(i0, blnk, i0, i0, k)
            !           get user exit command value
            CALL zgtret(iret)
            skount = 0
         END IF
         IF (i < Dsncnt .AND. Torf > 1 .AND. fkount > Flines) THEN
            !           more to come and we're here because new page on file needed
            WRITE(Funit, 99001)
            !           reset line number in file
            fkount = 3
         END IF
         IF ((iret == 1 .AND. i < Dsncnt) .OR. (iret == 2 .AND. iscr > 1)) THEN
            !           user wants to continue and theres more to do
            !           OR go back and theres room to back up
            !           write out heading for next screen
            IF (Torf > 1 .AND. fkount == 3) THEN
               !             more to come, start of new page, write header to file
               CALL prtstr(Funit, Buflen, Head(1, 2))
               !               include dates header
               IF (Begend == 1) CALL prtstr(Funit, Buflen, Head(1, 4))
               CALL prtstr(Funit, Buflen, Head(1, 3))
               fkount = fkount + 2 + Begend
            END IF
            IF ((Torf == 1 .OR. Torf == 3) .AND. skount == 0) THEN
               !             to terminal, start of new screen
               CALL zbldwr(Buflen, Head(1, 2), i1, -i1, k)
               !               extra line for dates
               IF (Begend == 1) CALL zbldwr(Buflen, Head(1, 4), i0, -i1, k)
               CALL zbldwr(Buflen, Head(1, 3), i0, -i1, k)
               skount = skount + 2 + Begend
            END IF
            IF (iret == 1) THEN
               !             save first dataset index for next screen
               iscr = i + 1
            ELSE IF (iret == 2) THEN
               !             user wants to back up one screen
               k = i - iscr + 1
               i = iscr - k - 1
               !               only back up to first dataset
               IF (i < 0) i = 0
               iscr = i + 1
               iret = 1
            END IF
         END IF
      END IF
      IF (i >= Dsncnt .OR. iret/=1) THEN

         !     turn off previous and interrupt commands
         i = 4
         CALL zstcma(i, i0)
         i = 16
         CALL zstcma(i, i0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("1", //)

END SUBROUTINE tbaout


SUBROUTINE tbalis(Messfl, Sclu, Wdmsfl, Dsncnt, Dsnbuf, Fullfg, Knt, Maxatr, Begend, Saind, Torf, &
      & Funit, Headr, Slines, Flines)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Maxatr
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsnbuf
   INTEGER, INTENT(IN) :: Fullfg
   INTEGER, INTENT(IN) :: Knt
   INTEGER, INTENT(IN) :: Begend
   INTEGER, INTENT(IN), DIMENSION(Maxatr) :: Saind
   INTEGER, INTENT(IN) :: Torf
   INTEGER, INTENT(IN) :: Funit
   CHARACTER(1), INTENT(IN), DIMENSION(78) :: Headr
   INTEGER, INTENT(IN) :: Slines
   INTEGER, INTENT(IN) :: Flines
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: drec, dsaind, fkount, i, i0, i1, i50, iap, ids, iind, ilen, init, iret, isc, j, &
         & lsacnt, psa, psind, retcod, samax, scfg, sgrp, skount
   INTEGER, DIMENSION(6) :: edat, sdat
   INTEGER, EXTERNAL :: lenstr, wdgivl
   INTEGER, DIMENSION(20) :: scind
   CHARACTER(1), DIMENSION(78) :: tbuff
   EXTERNAL datlst, gettxt, pmxtfi, pmxtxi, prtstr, wddsck, wdsalv, wtfndt, zbldwr, zgtret, zipc, &
         & zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Output attributes from selected data sets in single
   !     column list format to the screen, a file, or both.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number for WDM file
   !     DSNCNT - number of datasets in DSN buffer
   !     DSNBUF - array of datasets in buffer
   !     FULLFG - indicator to list full set of available attributes
   !              0 - list only selected attributes
   !              1 - list full set of available attributes
   !     HEADR  - character string containing header for file output
   !     KNT    - number of attributes to be listed
   !     MAXATR - max number of attributes able to be listed
   !     BEGEND - indicator flag for data begin and end dates
   !              1 - output dates
   !              2 - do not output dates
   !     SAIND  - search attribute index numbers
   !     TORF   - indicator flag for output destination
   !              1 - terminal
   !              2 - flat file
   !              3 - both terminal and file
   !     FUNIT  - Fortran unit number of output table
   !     SLINES - number of lines per screen for output to terminal
   !     FLINES - number of lines per page for output to file

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i50 = 50
   iap = 10
   blnk(1) = " "
   fkount = 0

   !     allow previous and interrupt commands
   i = 4
   CALL zstcma(i, i1)
   i = 16
   CALL zstcma(i, i1)

   IF (Torf == 1 .OR. Torf == 3) THEN
      !       output going to screen
      scfg = 1
   ELSE
      scfg = 0
   END IF
   init = 1

   ids = 0
   !       loop through selected data sets
   100 ids = ids + 1
   !       get directory record
   CALL wddsck(Wdmsfl, Dsnbuf(ids), drec, retcod)
   !       get number of attributes available on data set
   psa = wdgivl(Wdmsfl, drec, iap)
   samax = wdgivl(Wdmsfl, drec, psa)
   IF (scfg == 1 .AND. samax > Slines - 3 .AND. (Knt > Slines - 3 .OR. Fullfg == 1)) THEN
      !         more attributes to output than will fit on one screen
      !         keep track of screens output
      isc = 1
      scind(isc) = 1
   ELSE
      !         don't need to keep track of screens
      isc = -1
   END IF
   !       get header
   sgrp = 2
   IF (scfg == 1) THEN
      !         output header to screen
      CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, -i1, i1, Dsnbuf(ids))
      init = 0
      skount = 2
   END IF
   IF (Torf > 1) THEN
      !         output going to file
      IF (fkount == 0) THEN
         !           1st page, include header at top of page
         WRITE(Funit, 99001) char(12), Headr

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(a1, /, 78A1, /)
      ELSE
         !           just start new page
         WRITE(Funit, 99002) char(12)
      END IF
      CALL pmxtfi(Messfl, Funit, Sclu, sgrp, i1, Dsnbuf(ids))
      fkount = 5
   END IF
   IF (Fullfg == 1) THEN
      !         list all available attributes
      lsacnt = samax
   ELSE
      !         list only selected attributes
      lsacnt = Knt
   END IF
   iret = 1
   IF (lsacnt > 0) THEN
      !         write out attributes
      iind = 0
      Loop_1_1: DO
         !           loop through attributes
         iind = iind + 1
         IF (Fullfg == 1) THEN
            !             get next available attribute index from data-set label
            psind = psa + 2 * iind
            dsaind = wdgivl(Wdmsfl, drec, psind)
         ELSE
            !             get next attribute index from array
            dsaind = Saind(iind)
         END IF
         CALL wdsalv(Messfl, Wdmsfl, drec, dsaind, tbuff, retcod)
         IF (retcod == 0) THEN
            !             value for attribute found
            j = 78
            ilen = lenstr(j, tbuff)
            IF (scfg == 1) THEN
               !               output buffer to screen
               CALL zbldwr(ilen, tbuff, init, -i1, j)
               init = 0
               skount = skount + 1
            END IF
            IF (Torf > 1) THEN
               !               output buffer to file
               CALL prtstr(Funit, ilen, tbuff)
               fkount = fkount + 1
            END IF
         END IF
         IF (scfg == 1 .AND. skount >= Slines) THEN
            !             hold screen for user to view
            CALL zbldwr(i0, blnk, init, i0, j)
            !             get user screen response value
            CALL zgtret(iret)
            IF (iret == 1) THEN
               !               on to next screen
               isc = isc + 1
               scind(isc) = iind + 1
            ELSE IF (iret == 2) THEN
               !               user wants previous screen
               IF (isc <= 2) THEN
                  !                 on 1st or 2nd screen for this data set, exit attribute loop
                  iind = lsacnt
                  IF (isc == 1) THEN
                     !                   1st screen, go back to start of previous data set
                     ids = ids - 2
                  ELSE
                     !                   2nd screen, restart this data set
                     ids = ids - 1
                  END IF
               ELSE
                  !                 go back to previous screen of attributes
                  isc = isc - 1
                  iind = scind(isc) - 1
               END IF
            ELSE IF (iret == 7) THEN
               !               user interupting listing, out of both loops
               iind = lsacnt
               ids = Dsncnt
            END IF
            skount = 0
            init = 1
         ELSE
            !             continue listing attributes
            iret = 1
         END IF
         IF (Torf > 1 .AND. fkount >= Flines) THEN
            !             more to come and we're here because new page on file needed
            WRITE(Funit, 99002) char(12)
            !             reset line number in file
            fkount = 4
         END IF
         IF (iind >= lsacnt) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF (iret == 1) THEN
      !         user continuing
      IF (Begend == 1) THEN
         !           try to write out starting and ending dates
         CALL wtfndt(Wdmsfl, Dsnbuf(ids), i1, drec, sdat, edat, retcod)
         IF (retcod == 0) THEN
            !             starting date
            CALL zipc(i50, blnk, tbuff)
            ilen = 20
            sgrp = 3
            CALL gettxt(Messfl, Sclu, sgrp, ilen, tbuff)
            j = 0
            CALL datlst(sdat, tbuff(19), j, retcod)
            ilen = 19 + j
            IF (scfg == 1) THEN
               !               output buffer to screen
               CALL zbldwr(ilen, tbuff, init, -i1, retcod)
               init = 0
            END IF
            !               output buffer to file
            IF (Torf > 1) CALL prtstr(Funit, ilen, tbuff)
            !             ending date
            CALL zipc(i50, blnk, tbuff)
            ilen = 20
            sgrp = 4
            CALL gettxt(Messfl, Sclu, sgrp, ilen, tbuff)
            CALL datlst(edat, tbuff(19), j, retcod)
            ilen = 19 + j
            !               output buffer to screen
            IF (scfg == 1) CALL zbldwr(ilen, tbuff, i0, -i1, retcod)
            !               output buffer to file
            IF (Torf > 1) CALL prtstr(Funit, ilen, tbuff)
         ELSE IF (retcod == -6) THEN
            !             no data present
            sgrp = 5
            ilen = 78
            CALL gettxt(Messfl, Sclu, sgrp, ilen, tbuff)
            IF (scfg == 1) THEN
               !               output to screen
               CALL zbldwr(ilen, tbuff, init, -i1, j)
               init = 0
            END IF
            !               output buffer to file
            IF (Torf > 1) CALL prtstr(Funit, ilen, tbuff)
         ELSE IF (retcod == -82) THEN
            !             no date information for this type data set
            sgrp = 6
            ilen = 78
            CALL gettxt(Messfl, Sclu, sgrp, ilen, tbuff)
            IF (scfg == 1) THEN
               !               output to screen
               CALL zbldwr(ilen, tbuff, init, -i1, j)
               init = 0
            END IF
            !               output buffer to file
            IF (Torf > 1) CALL prtstr(Funit, ilen, tbuff)
         END IF
      END IF
      IF (scfg == 1) THEN
         !           hold screen
         CALL zbldwr(i0, blnk, i0, i0, j)
         !           get user exit command
         CALL zgtret(iret)
         IF (iret == 2) THEN
            !             user wants previous from last screen of data set
            IF (isc > 1) THEN
               !               restart this data set
               ids = ids - 1
            ELSE
               !               back up one data set
               ids = ids - 2
            END IF
         ELSE IF (iret == 7) THEN
            !             user wants to interrupt listing
            ids = Dsncnt
         END IF
      END IF
   END IF
   IF (ids < Dsncnt .AND. ids >= 0) GOTO 100

   !     turn off previous and interrupt commands
   i = 4
   CALL zstcma(i, i0)
   i = 16
   CALL zstcma(i, i0)
   99002 FORMAT(a1, //)

END SUBROUTINE tbalis
