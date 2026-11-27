!

SUBROUTINE stspec(Messfl, Lsennm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXUVQ = 3000, MXGRP = 20, MXROW = 295
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), INTENT(IN) :: Lsennm
   !
   ! Local variable declarations
   !
   CHARACTER(64), DIMENSION(MXUVQ) :: acond, cdesc
   REAL, DIMENSION(MXUVQ) :: adef, amax, amin, aval
   INTEGER, DIMENSION(MXUVQ) :: aint, akey, conflg, datflg
   CHARACTER(6), DIMENSION(MXUVQ) :: auvq
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(3, MXUVQ) :: cac
   CHARACTER(78) :: chead
   INTEGER, DIMENSION(1) :: clen, msel, opmod
   CHARACTER(36) :: cmess
   CHARACTER(1), DIMENSION(120) :: cstr1
   CHARACTER(120) :: cstrin
   CHARACTER(1), DIMENSION(6) :: ctxt
   CHARACTER(6) :: ctxt6, uvname, uvquan
   INTEGER, DIMENSION(2) :: cval, uccnt, ustrln, vlinfg
   CHARACTER(15) :: cwloc
   CHARACTER(64) :: desc1
   INTEGER :: erec, i, i0, i1, i120, i2, i3, i4, i6, icnt, id, ifound, igroup, ilen, intfg, inum, &
         & ipos, iret, iret1, itemp, j, nrow, oflow, resp, retcod, retflg, sclu, sgrp, srec, &
         & urspln, uvqfil
   CHARACTER(64), DIMENSION(MXROW) :: gacond, gcdesc
   REAL, DIMENSION(MXROW) :: gadef, gamax, gamin, gaval
   INTEGER, DIMENSION(MXROW) :: gaint, gakey, gcon, gdat, grecno
   CHARACTER(6), DIMENSION(MXROW) :: gauvq
   CHARACTER(1), DIMENSION(3, MXROW) :: gcac
   CHARACTER(6), DIMENSION(MXROW, MXGRP) :: gcont
   CHARACTER(64), DIMENSION(MXGRP) :: gdesc
   CHARACTER(6), DIMENSION(MXGRP) :: gname
   INTEGER, DIMENSION(MXGRP) :: gnum
   CHARACTER(1), DIMENSION(63, MXGRP) :: grops
   INTEGER, EXTERNAL :: lenstr, zcmdon
   REAL :: tdef, tmax, tmin
   CHARACTER(1), DIMENSION(5000) :: urspst
   EXTERNAL carvar, cvarar, getfun, getse, pmxcnw, prntxt, q1edit, q1init, qgetco, qgetct, qgetop, &
         & qresp, qrspin, qscstv, qsetco, qsetct, qsetop, qupcas, stspar, stspfa, stspgr, stspmo, &
         & uvq2ws, ws2uvn, zgtret, zipc, zstcma, zwrscr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     scenario translator for special actions

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     LSENNM - scenario name

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i6 = 6
   i120 = 120
   sclu = 58

   !     check to see if any special actions records exist
   id = 9
   CALL getse(id, i1, srec, erec)
   IF (srec == 0) THEN
      !       no special actions records exist in this uci file
      sgrp = 12
      CALL prntxt(Messfl, sclu, sgrp)
   ELSE
      !       have some special actions records

      !       open file for uvquan info
      CALL getfun(i1, uvqfil)
      OPEN(UNIT = uvqfil, FILE="uvquan.inp", STATUS="OLD", ERR=100)

      !       let user know that processing is going on
      sgrp = 60
      CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, i)

      ctxt6 = "      "
      igroup = 0
      nrow = 0
      Loop_1_1: DO
         !         read each line of uvquan file
         READ(uvqfil, 99002, ERR=150, END=50) cstrin
         99002 FORMAT(a120)
         CALL cvarar(i120, cstrin, i120, cstr1)
         ilen = lenstr(i120, cstr1)
         IF (ilen > 0) THEN
            !           something on this line
            READ(cstrin, 99001, ERR=150, END=50) uvquan, desc1, tmin, tmax, tdef

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(a6, 4X, a64, 6X, 3G10.5)
            cwloc = " "
            uvname = " "
            !           find global workspace location which corresponds to this uvquan
            CALL uvq2ws(uvquan, srec, erec, intfg, cwloc)
            IF (cwloc/="          ") THEN
               !             found global workspace location, find corresponding uvname
               CALL ws2uvn(cwloc, srec, erec, uvname)
               IF (uvname/="      ") THEN
                  !               look for this name in spec-act records
                  !               let user know that processing is going on
                  i = 20
                  IF (zcmdon(i) == 0) THEN
                     !                 quiet not on, no middle window
                     i = 11
                     j = 24
                  ELSE
                     !                 quiet on, middle window on
                     i = 8
                     j = 24
                  END IF
                  cmess = "Finding occurrances of UVQUAN " // uvquan
                  CALL zwrscr(cmess, i, j)

                  !               call routine to find all occurrances of this UVQUAN
                  CALL stspfa(srec, erec, intfg, uvquan, uvname, desc1, tmin, tmax, tdef, MXUVQ, &
                        & nrow, datflg, conflg, akey, aval, amin, amax, adef, aint, cac, auvq, &
                        & cdesc, acond)
               END IF
            END IF
         END IF
         IF (ilen <= 0) THEN

            retcod = 0
            IF (ilen == 0) THEN
               !         found blank line
               !         let user know that groups being processed
               i = 20
               IF (zcmdon(i) == 0) THEN
                  !           quiet not on, no middle window
                  i = 11
                  j = 24
               ELSE
                  !           quiet on, middle window on
                  i = 8
                  j = 24
               END IF
               cmess = "     Processing UVQUAN groups       "
               CALL zwrscr(cmess, i, j)
               !         now read group information
               CALL stspgr(uvqfil, MXGRP, MXROW, igroup, gnum, gname, gcont, gdesc, retcod)
            END IF
            IF (retcod/=1) EXIT Loop_1_1
            GOTO 150
         END IF
      END DO Loop_1_1

      50 CLOSE(UNIT = uvqfil)
      CALL getfun(i2, uvqfil)

      IF (nrow == 0) THEN
         !         did not find any uvquans to show
         sgrp = 13
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE
         !         do screen to choose option
         !         turn on 'Prev' command
         CALL zstcma(i4, i1)
         IF (igroup > 0) THEN
            opmod(1) = 3
         ELSE
            opmod(1) = 2
         END IF
         cval(1) = 0
         Loop_1_5: DO
            !           assume wont need to return to this screen
            retflg = 0
            IF (igroup > 0) THEN
               sgrp = 30
            ELSE
               sgrp = 31
            END IF
            CALL q1init(Messfl, sclu, sgrp)
            msel(1) = 1
            CALL qsetop(i1, i1, msel, msel, opmod)
            !           set valid values for names and groups
            vlinfg(1) = 1
            uccnt(1) = 1
            ustrln(1) = 6
            CALL cvarar(i6, auvq(1), i6, urspst(1))
            oflow = 0
            IF (nrow > 1) THEN
               !             fill in the rest of the uvquan names
               DO i = 2, nrow
                  IF (auvq(i)/=auvq(i - 1)) THEN
                     !                 dont have this uvquan name in valid list yet
                     ipos = (uccnt(1) * 6) + 1
                     IF (ipos < 4900 .AND. uccnt(1) < 400) THEN
                        !                   room in buffer
                        CALL cvarar(i6, auvq(i), i6, urspst(ipos))
                        uccnt(1) = uccnt(1) + 1
                     ELSE
                        !                   overflow in valid responses
                        oflow = 1
                     END IF
                  END IF
               END DO
            END IF
            !             overflow in valid responses, dont use valid names
            IF (oflow == 1) vlinfg(1) = 0
            urspln = uccnt(1) * 6
            !           needs to be all upper case for aide
            CALL qupcas(urspln, urspst)
            IF (igroup > 0) THEN
               CALL qscstv(i1, i4, vlinfg, uccnt, ustrln, urspln, urspst)
               CALL qsetco(i1, cval)
            ELSE
               CALL qscstv(i1, i3, vlinfg, uccnt, ustrln, urspln, urspst)
               CALL qsetco(i1, cval)
            END IF
            IF (oflow == 1) THEN
               !             need to set actual character string
               clen(1) = 6
               CALL cvarar(clen(1), ctxt6, clen(1), ctxt)
               CALL qsetct(i1, clen, clen(1), ctxt)
            END IF
            CALL q1edit(iret)
            IF (iret == 1) THEN
               !             user wants to continue
               retflg = 1
               CALL qgetop(i1, opmod)
               CALL qgetco(i1, cval)
               IF (oflow == 1) THEN
                  !               need to get actual character string
                  clen(1) = 6
                  CALL qgetct(i1, clen, clen(1), ctxt)
                  CALL carvar(clen(1), ctxt, clen(1), ctxt6)
               END IF
               IF (opmod(1) == 1) THEN
                  !               user wants to modify one uvquan
                  IF (oflow == 0) THEN
                     !                 didnt overflow valid buffer
                     inum = 1
                     IF (cval(1)/=1) THEN
                        !                   find the 'cval(1)'th uvquan name
                        inum = 1
                        i = 1
                        Loop_2_2: DO
                           inum = inum + 1
                           !                       count this one
                           IF (auvq(inum)/=auvq(inum - 1)) i = i + 1
                           IF (i == cval(1)) EXIT Loop_2_2
                        END DO Loop_2_2
                     END IF
                  ELSE
                     !                 overflowed valid buffer
                     ifound = 0
                     inum = 1
                     Loop_2_3: DO
                        IF (auvq(inum) == ctxt6) THEN
                           !                     found it in the list
                           ifound = 1
                        ELSE
                           inum = inum + 1
                        END IF
                        IF (ifound/=0 .OR. inum >= nrow) EXIT Loop_2_3
                     END DO Loop_2_3
                  END IF
                  IF (oflow == 0 .OR. (oflow == 1 .AND. ifound == 1)) THEN
                     !                 find out how many of these uvquans exist
                     icnt = 1
                     IF (inum < nrow) THEN
                        !                   have some more records to check
                        i = inum
                        Loop_2_4: DO
                           i = i + 1
                           !                       count this one
                           IF (auvq(inum) == auvq(i)) icnt = icnt + 1
                           IF (i >= nrow .OR. auvq(inum)/=auvq(i)) EXIT Loop_2_4
                        END DO Loop_2_4
                     END IF
                     IF (icnt == 1) THEN
                        !                   only one line with this uvquan
                        CALL stspmo(Messfl, sclu, datflg(inum), conflg(inum), akey(inum), &
                              & aval(inum), amin(inum), amax(inum), adef(inum), aint(inum), &
                              & cac(1, inum), auvq(inum), cdesc(inum), acond(inum))
                     ELSE IF (icnt > 1) THEN
                        !                   several lines include this uvquan name
                        !                     can only do as many as fit on one screen
                        IF (icnt > 295) icnt = 295
                        DO j = 1, icnt
                           gdat(j) = datflg(inum + j - 1)
                           gcon(j) = conflg(inum + j - 1)
                           gakey(j) = akey(inum + j - 1)
                           gaval(j) = aval(inum + j - 1)
                           gamin(j) = amin(inum + j - 1)
                           gamax(j) = amax(inum + j - 1)
                           gadef(j) = adef(inum + j - 1)
                           gaint(j) = aint(inum + j - 1)
                           gcac(1, j) = cac(1, inum + j - 1)
                           gcac(2, j) = cac(2, inum + j - 1)
                           gcac(3, j) = cac(3, inum + j - 1)
                           gauvq(j) = auvq(inum + j - 1)
                           gcdesc(j) = cdesc(inum + j - 1)
                           gacond(j) = acond(inum + j - 1)
                           grecno(j) = inum + j - 1
                        END DO
                        !                   do screen to modify
                        chead = "View table and select row to modify:"
                        CALL stspar(Messfl, sclu, icnt, chead, gdat, gcon, gakey, gaval, gamin, &
                              & gamax, gadef, gaint, gcac, gauvq, gcdesc, gacond)
                        !                   now put records back
                        DO i = 1, icnt
                           datflg(grecno(i)) = gdat(i)
                           aval(grecno(i)) = gaval(i)
                           cac(1, grecno(i)) = gcac(1, i)
                           cac(2, grecno(i)) = gcac(2, i)
                           cac(3, grecno(i)) = gcac(3, i)
                        END DO
                     END IF
                  ELSE
                     !                 this name does not exist
                     sgrp = 32
                     CALL prntxt(Messfl, sclu, sgrp)
                  END IF
               ELSE IF (opmod(1) == 2 .AND. igroup > 0) THEN
                  !               user wants to modify a group of uvquans
                  !               do menu screen to determine which group
                  i = MXGRP * 63
                  blnk = " "
                  CALL zipc(i, blnk, grops)
                  !               build group option character strings
                  DO i = 1, igroup
                     CALL cvarar(i6, gname(i), i6, grops(1, i))
                     grops(8, i) = "-"
                     j = 54
                     CALL cvarar(j, gdesc(i), j, grops(10, i))
                  END DO
                  i = 63
                  CALL qrspin(igroup, i, grops)
                  sgrp = 40
                  CALL qresp(Messfl, sclu, sgrp, resp)
                  CALL zgtret(iret1)
                  IF (iret1 == 1) THEN
                     !                 user wants to continue
                     icnt = 0
                     DO i = 1, gnum(resp)
                        DO j = 1, nrow
                           IF (gcont(i, resp) == auvq(j) .AND. icnt < MXROW) THEN
                              !                       found a record to save
                              icnt = icnt + 1
                              gdat(icnt) = datflg(j)
                              gcon(icnt) = conflg(j)
                              gakey(icnt) = akey(j)
                              gaval(icnt) = aval(j)
                              gamin(icnt) = amin(j)
                              gamax(icnt) = amax(j)
                              gadef(icnt) = adef(j)
                              gaint(icnt) = aint(j)
                              gcac(1, icnt) = cac(1, j)
                              gcac(2, icnt) = cac(2, j)
                              gcac(3, icnt) = cac(3, j)
                              gauvq(icnt) = auvq(j)
                              gcdesc(icnt) = cdesc(j)
                              gacond(icnt) = acond(j)
                              grecno(icnt) = j
                           END IF
                        END DO
                     END DO
                     !                 do screen to modify
                     chead = "Group " // gname(resp) // " - " // gdesc(resp)
                     CALL stspar(Messfl, sclu, icnt, chead, gdat, gcon, gakey, gaval, gamin, &
                           & gamax, gadef, gaint, gcac, gauvq, gcdesc, gacond)
                     !                 now put records back
                     DO i = 1, icnt
                        datflg(grecno(i)) = gdat(i)
                        aval(grecno(i)) = gaval(i)
                        cac(1, grecno(i)) = gcac(1, i)
                        cac(2, grecno(i)) = gcac(2, i)
                        cac(3, grecno(i)) = gcac(3, i)
                     END DO
                  END IF
               ELSE IF (opmod(1) == 3 .OR. (opmod(1) == 2 .AND. igroup == 0)) THEN
                  !               user wants to modify all uvquans
                  chead = "View summary table and select row to modify:"
                  IF (nrow <= MXROW) THEN
                     CALL stspar(Messfl, sclu, nrow, chead, datflg, conflg, akey, aval, amin, &
                           & amax, adef, aint, cac, auvq, cdesc, acond)
                  ELSE
                     itemp = MXROW
                     CALL stspar(Messfl, sclu, itemp, chead, datflg, conflg, akey, aval, amin, &
                           & amax, adef, aint, cac, auvq, cdesc, acond)
                  END IF
               END IF
            END IF
            IF (iret/=1 .OR. retflg/=1) THEN
               !         turn off 'Prev' command
               CALL zstcma(i4, i0)
               EXIT Loop_1_5
            END IF
         END DO Loop_1_5
      END IF

      RETURN
      !         do screen for error in opening uvquan file
      100 sgrp = 10
      CALL prntxt(Messfl, sclu, sgrp)
      RETURN
      !         do screen for error in reading uvquan file
      150 sgrp = 11
      CALL prntxt(Messfl, sclu, sgrp)

   END IF

END SUBROUTINE stspec


SUBROUTINE stspar(Messfl, Sclu, Nrow, Chead, Datflg, Conflg, Akey, Aval, Amin, Amax, Adef, Aint, &
      & Cac, Auvq, Cdesc, Acond)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXUVQ = 3000
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nrow
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(78) :: Chead
   INTEGER, DIMENSION(Nrow) :: Datflg
   INTEGER, DIMENSION(Nrow) :: Conflg
   INTEGER, DIMENSION(Nrow) :: Akey
   REAL, DIMENSION(Nrow) :: Aval
   REAL, DIMENSION(Nrow) :: Amin
   REAL, DIMENSION(Nrow) :: Amax
   REAL, DIMENSION(Nrow) :: Adef
   INTEGER, DIMENSION(Nrow) :: Aint
   CHARACTER(1), DIMENSION(3, Nrow) :: Cac
   CHARACTER(6), DIMENSION(Nrow) :: Auvq
   CHARACTER(64), DIMENSION(Nrow) :: Cdesc
   CHARACTER(64), DIMENSION(Nrow) :: Acond
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(78) :: chead1
   INTEGER, DIMENSION(3) :: clen
   CHARACTER(1), DIMENSION(42, MXUVQ) :: ctxt
   INTEGER, DIMENSION(2, MXUVQ) :: cval, cval2
   INTEGER :: i, i1, i2, i3, i6, i78, im1, iret, retflg, sgrp, tlen
   EXTERNAL cvarar, q2edit, q2gtco, q2init, q2scob, q2sctb, q2setr, q2stco, stspmo, zbldwr, zmnsst
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     scenario translator for special actions action row screen

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     NROW   - number of rows for action-row screen
   !     DATFLG - dated or undated special action flag
   !     CONFLG - conditional special action flag
   !     AKEY   - array of uci buffer keys for each record
   !     AVAL   - array of values for each special action
   !     AMIN   - array of min values for each special action
   !     AMAX   - array of max values for each special action
   !     ADEF   - array of default values for each special action
   !     AINT   - array of integer value flags
   !     CAC    - array of action codes for each special action
   !     AUVQ   - array of uvquan names
   !     CDESC  - array of uvquan descriptions
   !     ACOND  - array of conditional strings
   !     CHEAD  - header string

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i1 = 1
   i2 = 2
   i3 = 3
   i6 = 6
   i78 = 78
   CALL cvarar(i78, Chead, i78, chead1)

   !       assume wont need to return to this screen
   100 retflg = 0
   CALL zbldwr(i78, chead1, i1, im1, i)
   CALL zmnsst
   sgrp = 1
   CALL q2init(Messfl, Sclu, sgrp)
   clen(1) = 6
   clen(2) = 33
   clen(3) = 3
   tlen = clen(1) + clen(2) + clen(3)
   DO i = 1, Nrow
      CALL cvarar(i6, Auvq(i), i6, ctxt(1, i))
      CALL cvarar(clen(2), Cdesc(i), clen(2), ctxt(7, i))
      ctxt(40, i) = Cac(1, i)
      ctxt(41, i) = Cac(2, i)
      ctxt(42, i) = Cac(3, i)
      cval(1, i) = 1
      cval(2, i) = 1
      cval2(1, i) = Datflg(i)
      cval2(2, i) = Conflg(i)
   END DO
   CALL q2stco(i2, Nrow, cval)
   CALL q2sctb(i3, clen, tlen, i3, Nrow, ctxt)
   CALL q2scob(i2, i6, Nrow, cval2)
   CALL q2setr(i1, Nrow, Aval)
   CALL q2edit(Nrow, iret)
   IF (iret == 1) THEN
      !         user wants to continue
      CALL q2gtco(i2, Nrow, cval)
      i = 1
      Loop_1_1: DO
         !           check each row for action desired
         IF (cval(1, i) == 2) THEN
            !             modify this row
            CALL stspmo(Messfl, Sclu, Datflg(i), Conflg(i), Akey(i), Aval(i), Amin(i), Amax(i), &
                  & Adef(i), Aint(i), Cac(1, i), Auvq(i), Cdesc(i), Acond(i))
            retflg = 1
            i = i + 1
         ELSE
            !             look at the next row
            i = i + 1
         END IF
         IF (i > Nrow) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (iret == 1 .AND. retflg == 1) GOTO 100

END SUBROUTINE stspar


SUBROUTINE stspmo(Messfl, Sclu, Datflg, Conflg, Akey, Aval, Amin, Amax, Adef, Aint, Cac, Auvq, &
      & Cdesc, Acond)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(INOUT) :: Datflg
   INTEGER, INTENT(IN) :: Conflg
   INTEGER :: Akey
   REAL, INTENT(INOUT), DIMENSION(1) :: Aval
   REAL, DIMENSION(1) :: Amin
   REAL, DIMENSION(1) :: Amax
   REAL, DIMENSION(1) :: Adef
   INTEGER, INTENT(IN) :: Aint
   CHARACTER(1), INTENT(INOUT), DIMENSION(3) :: Cac
   CHARACTER(6) :: Auvq
   CHARACTER(64) :: Cdesc
   CHARACTER(64) :: Acond
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(4) :: clen
   CHARACTER(1), DIMENSION(137) :: ctxt1
   INTEGER :: i0, i1, i3, i4, i5, i6, resp, sgrp, tlen
   INTEGER, DIMENSION(1) :: idef, imax, imin, msel, opval
   INTEGER, DIMENSION(5) :: itmp
   INTEGER, DIMENSION(6) :: ival
   CHARACTER(80) :: ucibf
   EXTERNAL cvarar, getuci, hdatgt, preuci, q1edit, q1init, qgetct, qgeti, qgetop, qgetr, qscsti, &
         & qscstr, qsetct, qseti, qsetop, qsetr, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     scenario translator for special actions modify screen

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     DATFLG - dated or undated special action flag
   !     CONFLG - conditional special action flag
   !     AKEY   - uci buffer keys for this record
   !     AVAL   - value for this special action
   !     AMIN   - min value for this special action
   !     AMAX   - max value for this special action
   !     ADEF   - default value for this special action
   !     AINT   - integer value flag
   !     CAC    - action code for this special action
   !     AUVQ   - uvquan name
   !     CDESC  - uvquan description
   !     ACOND  - conditional string if applicable

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i5 = 5
   i6 = 6

   !     okay to modify this record
   IF (Conflg == 1) THEN
      !       not in a conditional
      sgrp = 20 + Aint
   ELSE
      !       in a conditional
      sgrp = 22 + Aint
   END IF
   CALL q1init(Messfl, Sclu, sgrp)
   IF (Conflg == 1) THEN
      !       not in a conditional
      clen(1) = 6
      clen(2) = 64
      clen(3) = 3
      tlen = clen(1) + clen(2) + clen(3)
      CALL cvarar(i6, Auvq, i6, ctxt1)
      CALL cvarar(clen(2), Cdesc, clen(2), ctxt1(7))
      ctxt1(71) = Cac(1)
      ctxt1(72) = Cac(2)
      ctxt1(73) = Cac(3)
      CALL qsetct(i3, clen, tlen, ctxt1)
   ELSE
      !       in a conditional
      clen(1) = 6
      clen(2) = 64
      clen(3) = 64
      clen(4) = 3
      tlen = clen(1) + clen(2) + clen(3) + clen(4)
      CALL cvarar(i6, Auvq, i6, ctxt1)
      CALL cvarar(clen(2), Cdesc, clen(2), ctxt1(7))
      CALL cvarar(clen(3), Acond, clen(3), ctxt1(71))
      ctxt1(135) = Cac(1)
      ctxt1(136) = Cac(2)
      ctxt1(137) = Cac(3)
      CALL qsetct(i4, clen, tlen, ctxt1)
   END IF
   CALL preuci(Akey)
   CALL getuci(i0, Akey, ucibf)
   READ(ucibf, 99001, ERR=100) ival(1), ival(2), ival(3), ival(4), ival(5)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(20X, i4, 4(1X, i2))
   GOTO 200
   100 Datflg = 1
   ival(1) = 0
   !       no dates entered, set defaults
   200 IF (ival(1) == 0) CALL hdatgt(ival, itmp)
   IF (Aint == 0) THEN
      CALL qsetr(i1, Aval)
      CALL qseti(i5, ival)
      !       set real min, max, default
      CALL qscstr(i1, i1, Amin, Amax, Adef)
   ELSE IF (Aint == 1) THEN
      ival(6) = ival(5)
      ival(5) = ival(4)
      ival(4) = ival(3)
      ival(3) = ival(2)
      ival(2) = ival(1)
      ival(1) = int(Aval(1))
      CALL qseti(i6, ival)
      !       set integer min, max, default
      imin(1) = int(Amin(1))
      imax(1) = int(Amax(1))
      idef(1) = int(Adef(1))
      CALL qscsti(i1, i1, imin, imax, idef)
   END IF
   msel(1) = 1
   opval(1) = Datflg
   CALL qsetop(i1, i1, msel, msel, opval)
   !     edit values
   CALL q1edit(resp)
   IF (resp == 1) THEN
      !       user wants to continue
      IF (Conflg == 1) THEN
         !         not in a conditional
         CALL qgetct(i3, clen, tlen, ctxt1)
         Cac(1) = ctxt1(71)
         Cac(2) = ctxt1(72)
         Cac(3) = ctxt1(73)
         IF (ctxt1(72) == " " .AND. ctxt1(73) == " ") THEN
            !           need to move up action code two places
            ucibf(58:58) = " "
            ucibf(59:59) = " "
            ucibf(60:60) = ctxt1(71)
         ELSE IF (ctxt1(73) == " ") THEN
            !           need to move up action code one place
            ucibf(58:58) = " "
            ucibf(59:59) = ctxt1(71)
            ucibf(60:60) = ctxt1(72)
         ELSE
            !           just store action codes
            ucibf(58:58) = ctxt1(71)
            ucibf(59:59) = ctxt1(72)
            ucibf(60:60) = ctxt1(73)
         END IF
      ELSE
         !         in a conditional
         CALL qgetct(i4, clen, tlen, ctxt1)
         Cac(1) = ctxt1(135)
         Cac(2) = ctxt1(136)
         Cac(3) = ctxt1(137)
         IF (ctxt1(136) == " " .AND. ctxt1(137) == " ") THEN
            !           need to move up action code two places
            ucibf(58:58) = " "
            ucibf(59:59) = " "
            ucibf(60:60) = ctxt1(135)
         ELSE IF (ctxt1(137) == " ") THEN
            !           need to move up action code one place
            ucibf(58:58) = " "
            ucibf(59:59) = ctxt1(135)
            ucibf(60:60) = ctxt1(136)
         ELSE
            !           just store action codes
            ucibf(58:58) = ctxt1(135)
            ucibf(59:59) = ctxt1(136)
            ucibf(60:60) = ctxt1(137)
         END IF
      END IF
      CALL qgetop(i1, opval)
      Datflg = opval(1)
      IF (Aint == 0) THEN
         !         real number
         CALL qgetr(i1, Aval)
         CALL qgeti(i5, ival)
         WRITE(ucibf(61:70), 99002) Aval(1)

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT(g10.5)
      ELSE
         !         integer
         CALL qgeti(i6, ival)
         WRITE(ucibf(61:70), 99003) ival(1)
         99003 FORMAT(i10)
         Aval(1) = float(ival(1))
         ival(1) = ival(2)
         ival(2) = ival(3)
         ival(3) = ival(4)
         ival(4) = ival(5)
         ival(5) = ival(6)
      END IF
      IF (Datflg == 1) THEN
         !         no, undated special action
         WRITE(ucibf(21:36), 99005)
         99005 FORMAT("                ")
      ELSE
         !         dated special action
         WRITE(ucibf(21:36), 99004) ival(1), ival(2), ival(3), ival(4), ival(5)
         99004 FORMAT(i4, 4(1X, i2))
      END IF
      CALL repuci(Akey, ucibf)
   END IF

END SUBROUTINE stspmo
