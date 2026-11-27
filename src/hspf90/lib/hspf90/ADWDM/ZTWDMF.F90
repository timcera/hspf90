!     ztwdmf.f 2.1 9/4/91

SUBROUTINE wmsgtp(wdmsfl, dsn, gnum, class, retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         real64
   USE hspf_option_field_state, ONLY: &
         mxcon, &
         opset, &
         opstno, &
         opdef, &
         opbox, &
         oponof, &
         onftfl, &
         onftvl
   USE hspf_hidden_field_state, ONLY: &
         numhid, &
         hidfld, &
         hidbox, &
         hidval, &
         hidtfl
   USE hspf_callback_state, ONLY: &
         cbchid, &
         cbflid, &
         cbexid
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get message file dataset parameter info from WDM file
   !  (gets both PRM1 and PRM2 class info)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(OUT) :: class
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - dataset number
   !  GNUM   - question number to get
   !  CLASS  - class of info (1- PRM1, 2- PRM2)
   !  RETCOD - return code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone
   INTEGER, SAVE :: i0, i1, i4, i48, i8, i80, rdwrfg

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(1) :: cblnk
   INTEGER :: cind, confg, cont, dind, donfg, dpos, drec, find, glen, i, icol, id, iind, ilen, &
         & ipos, itmp, itmp2, j, k, lind, lmxfld, lmxrsl, mlen, oind, olen, ophide, opwid, &
         & order, qword, rind, tlen, tpos, txtfg
   CHARACTER(8), DIMENSION(mxfld) :: fdname, hidfnm
   INTEGER, DIMENSION(4) :: ival
   REAL :: ldef
   REAL, DIMENSION(2) :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rval, ival)

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   REAL(kind=real64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: chrint, cknblv, lenstr, strfnd, wdptcl, wdrcgo, wmspiv, wopwdc, zchkst, &
         & zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i4, i8, i48, i80, rdwrfg/0, 1, 4, 8, 48, 80, 1/
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, chrchr, wdnxdv, wdnxps, wmsbcs, wmscon, wmsdlm, wmsfbc, wmsgte, wmsp2s, &
         & wmspis, wmspos, wmsskb, wmssps, zipc, zipi, zljust, zscini, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tpos = 1
   donfg = 0
   txtfg = 0
   confg = 0
   blnk = " "
   fti = "I"
   ftr = "R"
   ftd = "D"
   ftc = "C"
   fto = "O"
   ftf = "F"
   help = "?"
   nflds = 0
   iind = 0
   rind = 0
   dind = 0
   cind = 0
   oind = 0
   find = 0
   cblnk(1) = " "
   nmhdrw = 0
   !  init callback IDs
   cbchid = 0
   cbflid = 0
   cbexid = 0
   !  set local version of max fields to remove
   !  any chance of parameter MXFLD being modified
   lmxfld = mxfld
   !  set local version of max response buffer length to remove
   !  any chance of parameter MXRSLN being modified
   lmxrsl = mxrsln

   !  check existence of question
   CALL wmsfbc(wdmsfl, dsn, gnum, drec, dpos, qword)

   IF (qword == 0) THEN
      !     bad question
      retcod = -40
   ELSE
      !     ok question, get details
      retcod = 0
   END IF

   IF (retcod == 0) THEN
      !     initialize screen parameters
      !         init response string
      IF (spinit == 0) CALL zipc(lmxrsl, blnk, rspstr)
      !         init screen name
      IF (zwnflg == 0) zscnam = " "
      !     initialize screen
      CALL zscini
      IF (hpinit == 0) THEN
         !        init to no help (both general and specific)
         CALL zstcma(1, 0)
         gptr = 0
         i = 64
         CALL zipi(i, i0, hptr)
      ELSE
         !        help set externally, turn it on
         CALL zstcma(1, 1)
      END IF
      !     init to no boxes next to fields
      CALL zipi(lmxfld, i0, opbox)
      CALL zipi(lmxfld, i0, opset)
      !     init option field conditionals
      CALL zipi(lmxfld, i0, oponof)
      CALL zipi(mxcon, i0, onftfl)
      CALL zipi(mxcon, i0, onftvl)
      !     no hidden fields
      numhid = 0
      !     turn on 'oops'
      CALL zstcma(8, 1)
      !     limits on
      CALL zstcma(6, 1)
      loop_1_4: DO

         !        get block control word
         lind = wdrcgo(wdmsfl, drec)
         qword = wibuff(dpos, lind)
         IF (qword > 0) THEN
            !           get parameters
            CALL wmsbcs(qword, class, id, order, tlen)

            IF (class == 5 .AND. id >= 3 .AND. id <= 7) THEN
               IF (id == 6) THEN
                  !                 help for file class, change id to mimic PRM1 help
                  id = 15
               ELSE
                  !                 set id to be ignored
                  id = 0
               END IF
            END IF

            IF (id > 0) THEN
               !              go to desired id
               SELECT CASE (id)
               CASE (1)
               CASE (2)
                  GOTO 5
               CASE (3)
                  GOTO 10
               CASE (4)
                  GOTO 5
               CASE (5)
                  GOTO 10
               CASE (6)
               CASE (7)
               CASE (8)
                  GOTO 10
               CASE (9)
                  GOTO 15
               CASE (10)
                  GOTO 10
               CASE (11)
                  GOTO 5
               CASE (12)
                  GOTO 5
               CASE (13)
                  GOTO 5
               CASE (14)
                  GOTO 5
               CASE (15)
                  GOTO 15
               CASE (16)
               CASE (17)
                  GOTO 20
               CASE (18)
                  GOTO 20
               CASE (19)
                  GOTO 5
               CASE (20)
                  GOTO 20
               CASE (21)
                  GOTO 10
               CASE (22)
                  GOTO 15
               CASE (23)
                  GOTO 5
               END SELECT

               !              get multiple records of text
               glen = 0
               mlen = 0
               IF (id == 1 .OR. id == 16) THEN
                  !                 set I to current number of lines in menu
                  i = zmnnli
               ELSE
                  i = 0
               END IF
               DO
                  !                 get records until end of id information
                  i = i + 1
                  CALL wmsgte(wdmsfl, tlen, i80, drec, dpos, glen, mlen, olen, tbuff, cont)
                  IF (id == 1) THEN
                     !                    screen text
                     txtfg = 1
                     IF (olen == 1) THEN
                        !                       blank line
                        zmntxt(i) = " "
                        zmnlen(i) = 0
                     ELSE
                        WRITE(zmntxt(i), 99001)(tbuff(j), j = 1, olen)
                        zmnlen(i) = olen
                     END IF
                  ELSE IF (id == 16 .AND. txtfg == 0) THEN
                     !                    header for PRM2 class
                     WRITE(zmntxt(i), 99001)(tbuff(j), j = 1, olen)
                     zmnlen(i) = olen
                  ELSE IF (spinit == 0) THEN
                     !                    valid or invalid responses, put in RSPSTR
                     IF (i == 1) THEN
                        !                       first line of responses, init counters
                        k = tpos
                        ccnt(order) = 1
                        !                       init default for character field
                        IF (ftyp(order) == ftc) cdef(cind) = 0
                     END IF
                     IF (ftyp(order) == ftf) THEN
                        !                       file type data field, put all _VALID text in RSPSTR
                        CALL chrchr(tlen, tbuff, rspstr(k))
                     ELSE
                        !                       parse valid responses into RSPSTR
                        DO j = 1, olen
                           IF (tbuff(j) == ",") THEN
                              !                             delimiter found
                              k = tpos + (ccnt(order) * flen(order))
                              ccnt(order) = ccnt(order) + 1
                           ELSE IF (tbuff(j)/=" ") THEN
                              rspstr(k) = tbuff(j)
                              k = k + 1
                           END IF
                        END DO
                     END IF
                     IF (cont == 0) THEN
                        !                       all done with responses, update pointers
                        !                       length of responses is field length * no. responses
                        IF (ftyp(order)/=ftf) tlen = flen(order) * ccnt(order)
                        IF (id == 6) THEN
                           !                          store position and length for valid response
                           fdval(order) = wmspiv(tpos, tlen)
                        ELSE IF (id == 7) THEN
                           !                          store position and length for invalid response
                           fdinv(order) = wmspiv(tpos, tlen)
                        END IF
                        tpos = tpos + tlen
                     END IF
                  END IF
                  IF (cont/=1) THEN
                     IF ((id == 1 .AND. (class == 1 .OR. class == 5)) .OR. (id == 16 .AND. class ==&
                           2)) &
                           & THEN
                        !                       save number of lines in menu
                        zmnnli = i
                        !                   save number of header rows
                        IF (class == 2) nmhdrw = zmnnli
                     END IF
                     GOTO 20
                  END IF
               END DO

               !              get one record of text
               5 glen = 0
               mlen = 0
               CALL wmsgte(wdmsfl, tlen, i80, drec, dpos, glen, mlen, olen, tbuff, cont)
               IF (id == 2) THEN
                  !                 new field, may need to fill in previous field (parm 1 only)
                  IF (nflds > 0 .AND. class == 1) THEN
                     !                    this is not the first field, check the previous one
                     i = scol(nflds) + flen(nflds) - 1
                     IF (zmntxt(flin(nflds))(scol(nflds):i) == " ") THEN
                        !                       nothing in field, should there be?
                        IF (flen(nflds) >= 4) THEN
                           !                          will use all of 'none' string
                           ilen = 4
                        ELSE
                           !                          only use allowable width of field
                           ilen = flen(nflds)
                        END IF
                        IF (ftyp(nflds) == fti .OR. ftyp(nflds) == ftr .OR. ftyp(nflds) == ftd) THEN
                           !                          numeric field, right justify 'none' in field
                           IF (ilen == 4) THEN
                              !                             push 'none' right side of field
                              ipos = scol(nflds) + flen(nflds) - 4
                           ELSE
                              !                             just start 'none' in 1st position of
                              ! field
                              ipos = scol(nflds)
                           END IF
                           CALL chrchr(ilen, cnone, zmntx1(ipos, flin(nflds)))
                        ELSE IF (ftyp(nflds) == ftc .AND. fdval(nflds) > 0) THEN
                           !                          character w/valids, left justify 'none' in
                           ! field
                           CALL chrchr(ilen, cnone, zmntx1(scol(nflds), flin(nflds)))
                        END IF
                     END IF
                  END IF
                  !                 update related parms
                  nflds = order
                  !                   only use 1st 8 characters of field name
                  IF (olen > 8) olen = 8
                  CALL carvar(olen, tbuff, i8, fdname(order))
                  fdfmt(order) = fdname(order)
                  j = index(fdfmt(order), "@")
                  !                   remove '@' from name for storage
                  IF (j > 0) fdfmt(order)(j:j) = " "
                  CALL zljust(fdfmt(order))
                  !                   file question being asked
                  IF (class == 5) ftyp(order) = ftc
                  IF (spinit == 0) THEN
                     !                    ok to init valid/invalid values
                     fdval(nflds) = 0
                     fdinv(nflds) = 0
                  END IF
                  frec(nflds) = 0
                  fslot(nflds) = 0
                  asdsfg(nflds) = " "
                  fprot(nflds) = 0
                  hptr(nflds) = 0
                  !                   PRM1 (or FILE) type, look for field id in screen text
                  IF (class == 1 .OR. class == 5) CALL wmssps(zmnnli, olen, tbuff, zmntxt, &
                        & flin(nflds), scol(nflds), flen(nflds), retcod)
               ELSE IF (id == 4 .AND. spinit == 0) THEN
                  !                 default value
                  IF (ftyp(order) == fti) THEN
                     !                    integer
                     idef(iind) = chrint(olen, tbuff)
                     ldef = idef(iind)
                  ELSE IF (ftyp(order) == ftr) THEN
                     !                    real
                     rdef(rind) = chrdec(olen, tbuff)
                     ldef = rdef(rind)
                  ELSE IF (ftyp(order) == ftd) THEN
                     !                    double precision
                     ddef(dind) = chrdpr(olen, tbuff)
                     ldef = REAL(ddef(dind), KIND=KIND(ldef))
                  ELSE IF (ftyp(order) == ftc .AND. fdval(order) > 0) THEN
                     !                    character, determine order in valid string
                     IF (olen < flen(order)) THEN
                        !                       put in blanks
                        DO j = olen + 1, flen(order)
                           tbuff(j) = blnk
                        END DO
                     END IF
                     CALL wmspis(fdval(order), j, k)
                     cdef(cind) = zchkst(flen(order), ccnt(order), tbuff, rspstr(j))
                  END IF
                  IF (olen <= flen(order) .AND. class == 1) THEN
                     !                    room for default (parm 1 type screens only)
                     IF (ftyp(order) == fti .OR. ftyp(order) == ftr .OR. ftyp(order) == ftd) THEN
                        !                       put numeric default in screen text (right justified)
                        IF (ldef > -999.0) THEN
                           !                          valid default
                           ipos = scol(order) + flen(order) - olen
                           CALL chrchr(olen, tbuff, zmntx1(ipos, flin(order)))
                        ELSE
                           !                          put 'none' in field
                           ipos = scol(order) + flen(order) - i4
                           CALL chrchr(i4, cnone, zmntx1(ipos, flin(order)))
                        END IF
                     ELSE IF (cdef(cind) > 0 .OR. ftyp(order) == ftf) THEN
                        !                       put character default in screen text (left
                        ! justified)
                        CALL chrchr(olen, tbuff, zmntx1(scol(order), flin(order)))
                     END IF
                  ELSE IF (class == 1) THEN
                     !                    no room for default in screen text
                     WRITE(99, *) "Not enough room for default of length", olen, " in field", &
                           & order
                  END IF
               ELSE IF (id == 19 .AND. zwnflg == 0) THEN
                  !                 window name for data screen,
                  !                 may need to fill in delimeters
                  CALL wmsdlm(zscnop, i48, tbuff)
                  !                 now fill in screen name
                  olen = lenstr(i48, tbuff)
                  WRITE(zscnam(1:olen), 99001)(tbuff(j), j = 1, olen)
               ELSE IF (id == 23) THEN
                  !                 hide another field based on this option field's value
                  numhid = numhid + 1
                  !                 store this field as the 'trigger' field for hiding
                  hidtfl(numhid) = order
                  IF (tbuff(2) == "N") THEN
                     !                    hide when this field is on
                     hidval(numhid) = 1
                  ELSE
                     !                    hide when this field is off
                     hidval(numhid) = 0
                  END IF
                  !                 find start of field name to hide
                  ipos = cknblv(olen - 3, tbuff(4)) + 3
                  !                 now find its length
                  ilen = strfnd(olen - ipos + 1, tbuff(ipos), i1, cblnk) - 1
                  !                 store in temp buffer to determine field number later on
                  CALL carvar(ilen, tbuff(ipos), i8, hidfnm(numhid))
                  !                 now get row/column info
                  j = 0
                  loop_2_1: DO
                     !                    parse out each number (upper left r/c, lower right r/c)
                     j = j + 1
                     ipos = ipos + ilen
                     !                    find start of number
                     i = cknblv(olen - ipos + 1, tbuff(ipos))
                     ipos = ipos + i - 1
                     !                    find length of number
                     ilen = strfnd(olen - ipos + 1, tbuff(ipos), i1, cblnk) - 1
                     !                     last number, no trailing blanks to find
                     IF (ilen <= 0 .AND. j == 4) ilen = olen - ipos + 1
                     ival(j) = chrint(ilen, tbuff(ipos))
                     IF (j >= 4) THEN
                        hidbox(numhid) = wopwdc(ival(1), ival(2), ival(3), ival(4))
                        EXIT loop_2_1
                     END IF
                  END DO loop_2_1
               END IF
               GOTO 20

               !              get numeric parameters
               10 DO i = 1, tlen / 4
                  CALL wdnxdv(wdmsfl, drec, dpos, ival(i))
               END DO
               IF (id == 3) THEN
                  !                 integer parms for id 3
                  CALL wmsp2s(ival(1), itmp, ilen, itmp2, fprot(order), icol)
                  IF (class == 2) THEN
                     !                    integer parms for PRM2 class, but not PRM1
                     flen(order) = ilen
                     scol(order) = icol
                     IF (itmp2 == 1) THEN
                        !                       ascending order for field
                        asdsfg(order) = "A"
                     ELSE IF (itmp2 == 2) THEN
                        !                       descending order for field
                        asdsfg(order) = "D"
                     END IF
                  END IF
                  IF (itmp == 1) THEN
                     !                    integer
                     ftyp(order) = fti
                     iind = iind + 1
                     IF (spinit == 0) THEN
                        !                       init min/max/default
                        imin(iind) = 0
                        imax(iind) = 0
                        idef(iind) = 0
                     END IF
                     apos(order) = iind
                  ELSE IF (itmp == 2) THEN
                     !                    real
                     ftyp(order) = ftr
                     rind = rind + 1
                     IF (spinit == 0) THEN
                        !                       init min/max/default
                        rmin(rind) = 0.0
                        rmax(rind) = 0.0
                        rdef(rind) = 0.0
                     END IF
                     apos(order) = rind
                  ELSE IF (itmp == 3) THEN
                     !                    double precision
                     ftyp(order) = ftd
                     dind = dind + 1
                     IF (spinit == 0) THEN
                        !                       init min/max/default
                        dmin(dind) = 0.0
                        dmax(dind) = 0.0
                        ddef(dind) = 0.0
                     END IF
                     apos(order) = dind
                  ELSE IF (itmp == 4) THEN
                     !                    character
                     ftyp(order) = ftc
                     cind = cind + 1
                     apos(order) = cind
                  ELSE IF (itmp == 5) THEN
                     !                    option type
                     ftyp(order) = fto
                     oind = oind + 1
                     apos(order) = oind
                     !                    restore field name to screen text (but not @ character)
                     i = scol(order) + 1
                     !                    determine length of field name
                     j = zlntxt(fdname(order))
                     zmntxt(flin(order))(i:i + j - 2) = fdname(order)(2:j)
                     !                    set initial 1st character to OFF value
                     zmntx1(scol(order), flin(order)) = " "
                  ELSE IF (itmp == 6) THEN
                     !                    file type
                     ftyp(order) = ftf
                     find = find + 1
                     apos(order) = find
                     zfilun(find) = 0
                  END IF
               ELSE IF (id == 5 .AND. spinit == 0) THEN
                  !                 range of values
                  IF (ftyp(order) == fti) THEN
                     !                    integer
                     imin(iind) = ival(1)
                     imax(iind) = ival(2)
                  ELSE IF (ftyp(order) == ftr) THEN
                     !                    real
                     rmin(rind) = rval(1)
                     rmax(rind) = rval(2)
                  ELSE IF (ftyp(order) == ftd) THEN
                     !                    double precision
                     dmin(dind) = rval(1)
                     dmax(dind) = rval(2)
                  END IF
               ELSE IF (id == 8 .AND. class == 1) THEN
                  !                 record and slot
                  CALL wmspis(ival(1), frec(order), fslot(order))
               ELSE IF (id == 8 .AND. class == 2) THEN
                  !                 number of values to pack on a record
                  !                 ZAROUT(NFLDS)= IVAL(1)
               ELSE IF (id == 10) THEN
                  !                 pcode and ucode
                  !                 CALL WMSPIS (IVAL(1),
                  !                 O                         PCODE(ORDER),UCODE(ORDER))
               ELSE IF (id == 21) THEN
                  !                 integer parameters for option type field
                  CALL wmspos(ival(1), opset(order), opstno(order), opdef(order), opwid, ophide, &
                        & opbox(order))
                  IF (opwid > 0) THEN
                     !                    use this as field length to highlight
                     IF (opwid > 1) THEN
                        !                       determine actual length of field to highlight
                        flen(order) = lenstr(opwid, zmntx1(scol(order), flin(order)))
                     ELSE
                        !                       highlight length must be at least 1
                        flen(order) = 1
                     END IF
                     IF (ophide > 0) THEN
                        !                       hide field name
                        i = scol(order) + 1
                        j = zlntxt(fdname(order)) - 1
                        zmntxt(flin(order))(i:i + j - 1) = " "
                     END IF
                  END IF
                  !                   put box next to field, store starting line and column
                  IF (opbox(order) == 1) opbox(order) = wdptcl(flin(order), scol(order))
               END IF
               GOTO 20

               !              text info, store pointers (or flags), but not text
               15 IF (id == 22) THEN
                  !                 conditional for option type fields
                  confg = 1
               ELSE IF (hpinit == 0) THEN
                  !                 get help pointers, save rec and offset
                  IF (id == 9) THEN
                     !                    option help
                     hptr(order) = wdptcl(drec, dpos)
                  ELSE
                     !                    general help for question
                     gptr = wdptcl(drec, dpos)
                  END IF
                  !                 help, turn on as available command
                  CALL zstcma(1, 1)
               END IF
               !              skip to end of help
               CALL wmsskb(wdmsfl, tlen, drec, dpos)

               !               table data info, skip over it
               20 IF (id == 17 .OR. id == 18 .OR. id == 20) CALL wmsskb(wdmsfl, tlen, drec, dpos)

            ELSE
               !              skip over data
               CALL wmsskb(wdmsfl, tlen, drec, dpos)
            END IF

            !           move to next data position
            CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, lind)
         ELSE
            !           question terminator
            donfg = 1
         END IF
         IF (donfg/=0) THEN

            IF (class == 1) THEN
               !              check last field for no value (parm 1 screens only)
               i = scol(nflds) + flen(nflds) - 1
               IF (zmntxt(flin(nflds))(scol(nflds):i) == " ") THEN
                  !                 nothing in field, should there be?
                  IF (flen(nflds) >= 4) THEN
                     !                    will use all of 'none' string
                     ilen = 4
                  ELSE
                     !                    only use allowable width of field
                     ilen = flen(nflds)
                  END IF
                  IF (ftyp(nflds) == fti .OR. ftyp(nflds) == ftr .OR. ftyp(nflds) == ftd) THEN
                     !                    numeric field, right justify 'none' in field
                     IF (ilen == 4) THEN
                        !                       push 'none' right side of field
                        ipos = scol(nflds) + flen(nflds) - 4
                     ELSE
                        !                       just start 'none' in 1st position of field
                        ipos = scol(nflds)
                     END IF
                     CALL chrchr(ilen, cnone, zmntx1(ipos, flin(nflds)))
                  ELSE IF (ftyp(nflds) == ftc .AND. fdval(nflds) > 0) THEN
                     !                    character w/valids, left justify 'none' in field
                     CALL chrchr(ilen, cnone, zmntx1(scol(nflds), flin(nflds)))
                  END IF
               END IF
            END IF

            IF (retcod == 0) THEN
               !              set some other parms
               cfld = 0
               loop_2_3: DO
                  !                 set current field, make sure not protected
                  cfld = cfld + 1
                  IF (fprot(cfld)/=2 .OR. cfld >= nflds) THEN
                     IF (nflds > 1 .AND. nflds == cfld .AND. fprot(cfld) == 2) THEN
                        !                       all fields protected, make current first
                        cfld = 1
                        !                       no 'Oops' allowed
                        CALL zstcma(8, 0)
                        !                       set flag to indicate all fields protected
                        qflag = 1
                     ELSE
                        !                       not all fields protected
                        qflag = 0
                     END IF
                     IF (class == 1 .OR. class == 5) THEN
                        !                       PRM1 type
                        zhllin = flin(cfld)
                        zdtyp = 3
                     ELSE
                        !                       PRM2 type
                        !             no header lines from message file, set to any pre-existing
                        ! lines
                        IF (nmhdrw == 0) nmhdrw = zmnnli
                        zhllin = nmhdrw + 1
                        zdtyp = 4
                        crow = 1
                        !                       window on
                        CALL zstcma(9, 1)
                     END IF
                     !                    conditionals for option fields?
                     !           yes, need to run through them again now that we know about fields
                     IF (confg == 1) CALL wmscon(wdmsfl, dsn, gnum, nflds, fdname, mxcon, oponof, &
                           & onftfl, onftvl)
                     IF (numhid > 0) THEN
                        !                       hidden fields exist, determine which fields they are
                        DO i = 1, numhid
                           !                          look for hidden field among field names
                           j = 0
                           loop_4_2: DO
                              j = j + 1
                              IF (hidfnm(i) == fdname(j)) THEN
                                 !                                found match
                                 hidfld(i) = j
                                 j = nflds
                              END IF
                              IF (j >= nflds) EXIT loop_4_2
                           END DO loop_4_2
                        END DO
                     END IF
                     zhlcol = scol(cfld)
                     zhllen = flen(cfld)
                     zcrlin = zhllin + 1
                     zcrcol = zhlcol + 1
                     EXIT loop_2_3
                  END IF
               END DO loop_2_3
            END IF
            !           always turn off parameter and help init flags
            spinit = 0
            hpinit = 0
            !           and screen name flag
            zwnflg = 0
            EXIT loop_1_4
         END IF
      END DO loop_1_4
   END IF

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE wmsgtp


SUBROUTINE wmsgtt(wdmsfl, dsn, gnum, initfg, olen, obuff, cont)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get message file dataset text from WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: initfg
   INTEGER, INTENT(INOUT) :: olen
   CHARACTER(1), INTENT(OUT), DIMENSION(olen) :: obuff
   INTEGER, INTENT(OUT) :: cont

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - dataset number
   !  GNUM   - question number to get
   !  INITFG - flag indicating start a new question
   !  0 - continue question, 1 - start new question
   !  OLEN   - length of text
   !  OBUFF  - output buffer of retrieved text
   !  CONT   - continuation flag, 1 - more text to read
   !  0 - end of text

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: dpos, glen, i48, mlen, rdwrfg
   INTEGER, SAVE :: drec, tlen

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: class, dind, donfg, i, id, j, k, lmax, order, qword, slen, spos, srec
   CHARACTER(1), DIMENSION(48) :: lbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, wdptcl, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i48, dpos, glen, mlen, rdwrfg/48, 0, 0, 0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxps, wmsbcs, wmsbcx, wmsdlm, wmsfbc, wmsgte, wmsskb, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set maximum output length
   lmax = olen

   IF (initfg == 1 .AND. dsn > 0) THEN
      !     new question, initialize counters
      dpos = 0
      glen = 0
      mlen = 0
      !     init screen name
      !JLK  ZSCNAM= ' '
      !     get first block control word and its location
      CALL wmsfbc(wdmsfl, dsn, gnum, drec, dpos, qword)

      donfg = 0
      loop_1_1: DO
         !        loop through all blocks first time through
         !        get block control word
         dind = wdrcgo(wdmsfl, drec)
         qword = wibuff(dpos, dind)
         IF (qword > 0) THEN
            !           data exists, decode bcw
            CALL wmsbcs(qword, class, id, order, tlen)
            IF (id == 1) THEN
               !              first time through, save current rec/pos
               srec = drec
               spos = dpos
               slen = tlen
               !              skip over data to look ahead for other directives
               CALL wmsskb(wdmsfl, tlen, drec, dpos)
            ELSE IF (id == 2) THEN
               !              help
               IF (hpinit == 0) THEN
                  !                 not set externally, turn on as available command
                  CALL zstcma(1, 1)
                  !                 save help pointer
                  gptr = wdptcl(drec, dpos)
               END IF
               !              skip over help text
               CALL wmsskb(wdmsfl, tlen, drec, dpos)
            ELSE IF (id == 19) THEN
               !              screen name
               i = 0
               j = 0
               CALL wmsgte(wdmsfl, tlen, i48, drec, dpos, i, j, k, lbuff, cont)
               IF (zwnflg == 0) THEN
                  !                 fill in screen name
                  zscnam = " "
                  !                 may need to fill in delimeters
                  CALL wmsdlm(zscnop, i48, lbuff)
                  !                 now fill in screen name
                  k = lenstr(i48, lbuff)
                  WRITE(zscnam(1:k), 99001)(lbuff(i), i = 1, k)

                  !                 + + + OUTPUT FORMATS + + +
                  99001 FORMAT(48A1)
               END IF
            END IF
            !           move to next data position
            CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
         ELSE
            !           at end of group
            donfg = 1
         END IF
         IF (donfg/=0) THEN

            !           set rec/pos back to saved position
            drec = srec
            dpos = spos
            tlen = slen
            EXIT loop_1_1
         END IF
      END DO loop_1_1
   END IF

   IF (dsn == -1) THEN
      CALL wmsbcx(wdmsfl, gnum, drec, dpos, class, id, order, tlen)
      glen = 0
      mlen = 0
   END IF

   !  always read a record of text
   CALL wmsgte(wdmsfl, tlen, lmax, drec, dpos, glen, mlen, olen, obuff, cont)
   !  always reset screen name flag and help init flag
   zwnflg = 0
   hpinit = 0

END SUBROUTINE wmsgtt


SUBROUTINE wmsgtm(wdmsfl, dsn, qnum, numb, width, clen, retcod)
   USE hspf_response_state, ONLY: &
         nans, &
         lans, &
         dans, &
         quinit, &
         rsinit, &
         zoplin, &
         zopcol, &
         zoplen, &
         quest, &
         tans
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get message file dataset menu info from WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: qnum
   INTEGER, INTENT(INOUT) :: numb
   INTEGER, INTENT(INOUT) :: width
   INTEGER, INTENT(INOUT) :: clen
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - dataset number
   !  QNUM   - question number to get
   !  NUMB   - number option flag (0- no numbers, 1- numbers)
   !  WIDTH  - column width
   !  CLEN   - column length
   !  RETCOD - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(1) :: cexc
   INTEGER :: class, cont, dind, donfg, dpos, drec, glen, i, i0, i1, i48, i64, i80, id, imenvl, &
         & ipos, j, lclen, llans, mlen, ncol, olen, order, qword, rdwrfg, scrfg, tlen
   CHARACTER(1), DIMENSION(80) :: tbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: cknblv, lenstr, strfnd, wdptcl, wdrcgo, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, chrchr, chrdel, qupcas, wdnxdv, wdnxps, wmsbcs, wmsdlm, wmsfbc, wmsgte, &
         & wmsmns, wmsskb, wmssps, zcnter, zipc, zipi, zscini, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i48 = 48
   i64 = 64
   i80 = 80
   rdwrfg = 1
   scrfg = 0
   donfg = 0
   blnk = " "
   cexc(1) = "!"
   IF (hpinit == 0) THEN
      !     assume no help available (both general and specific)
      gptr = 0
      CALL zipi(i64, i0, hptr)
      CALL zstcma(1, 0)
   END IF
   !  assume no centering
   zclen = 0
   zcwid = 0
   !  init line, column, and length of menu options
   CALL zipi(i64, i0, zoplin)
   CALL zipi(i64, i0, zopcol)
   CALL zipi(i64, i0, zoplen)

   !  check existence of question
   CALL wmsfbc(wdmsfl, dsn, qnum, drec, dpos, qword)

   IF (qword == 0) THEN
      !     bad question
      retcod = -40
   ELSE
      !     ok question, get details
      retcod = 0
   END IF

   IF (retcod == 0) THEN
      IF (rsinit == 0) THEN
         !        initialize valid responses
         i = 480
         CALL zipc(i, blnk, tans)
      END IF
      !     initialize screen
      CALL zscini
      !         init screen name
      IF (zwnflg == 0) zscnam = " "
      !     init commands
      DO i = 6, 11
         !        make these commands unavailable (not valid for menu screen)
         CALL zstcma(i, 0)
      END DO
      !     also turn off down/up page commands
      i = 14
      CALL zstcma(i, 0)
      i = 15
      CALL zstcma(i, 0)
      IF (quinit == 0) THEN
         !        initialize question
         i = 64
         CALL zipc(i, blnk, quest)
      ELSE
         !        put previously set title in menu text
         zmnlni = zmnnli + 1
         i = 78
         j = lenstr(i, quest)
         WRITE(zmntxt(zmnlni), 99001)(quest(i), i = 1, j)
         zmnlen(zmnlni) = j
      END IF
      loop_1_3: DO
         !        get block control word
         dind = wdrcgo(wdmsfl, drec)
         qword = wibuff(dpos, dind)
         IF (qword > 0) THEN
            !           get parameters
            CALL wmsbcs(qword, class, id, order, tlen)
            IF (id == 2) THEN
               !              move to data position and get integer word
               CALL wdnxdv(wdmsfl, drec, dpos, imenvl)
               !              split integer word into parameters
               CALL wmsmns(imenvl, dans, llans, numb, width, clen)
               !               length of options not set, set it
               IF (rsinit == 0) lans = llans
            ELSE IF (id == 1 .OR. id == 3 .OR. id == 4 .OR. id == 19) THEN
               !              get character data and put in correct parameter
               glen = 0
               mlen = 0
               CALL wmsgte(wdmsfl, tlen, i80, drec, dpos, glen, mlen, olen, tbuff, i)
               IF (id == 1 .AND. quinit == 0) THEN
                  !                 put title in menu text
                  zmnlni = zmnnli + 1
                  WRITE(zmntxt(zmnlni), 99001)(tbuff(i), i = 1, olen)
                  zmnlen(zmnlni) = olen
               ELSE IF (id == 3 .AND. rsinit == 0) THEN
                  !                 option
                  IF (scrfg == 1) THEN
                     !                    'screen' method in use, look for option in screen text
                     !PRH                 write (99,*)'OLEN,TBUFF',OLEN,(TBUFF(I),I=1,OLEN)
                     CALL wmssps(zmnnli, olen, tbuff, zmntxt, zoplin(order), zopcol(order), &
                           & zoplen(order), retcod)
                     IF (tbuff(1) == "@") THEN
                        !                       remove preceeding @ from option name
                        CALL chrdel(olen, i1, tbuff)
                        olen = olen - 1
                     END IF
                  ELSE
                     !                    generate screen positions with original algorithm
                     zoplin(order) = mod(order - 1, clen) + zmnlni + 2 + zclen
                     zopcol(order) = 1 + width * ((order - 1) / clen) + zcwid
                     !                   more lines in menu
                     IF (zoplin(order) > zmnnli) zmnnli = zoplin(order)
                  END IF
                  tlen = zopcol(order) + olen - 1
                  IF (tlen > 78) THEN
                     !                    out of space in screen buffer, need to cut it short
                     olen = olen - (tlen - 78)
                     tlen = 78
                  END IF
                  !                 make sure nothing out there to overwrite
                  i = cknblv(olen, zmntx1(zopcol(order), zoplin(order)))
                  IF (i > 0) THEN
                     !                    some text out there, don't overwrite it
                     tlen = tlen - (olen - i + 2)
                     olen = olen - (olen - i + 2)
                  END IF
                  WRITE(zmntxt(zoplin(order))(zopcol(order):tlen), 99001)(tbuff(i), i = 1, olen)
                  zmnlen(zoplin(order)) = zlntxt(zmntxt(zoplin(order)))
                  !PRH              write (99,*) 'ORDER,TLEN,LINE,COL',
                  !PRH              1               ORDER,TLEN,ZOPLIN(ORDER),ZOPCOL(ORDER)
                  !PRH              write (99,*) ZMNTXT(ZOPLIN(ORDER))
                  zoplen(order) = zlntxt(zmntxt(zoplin(order))(zopcol(order):tlen))
                  !                 convert option to upper case
                  CALL qupcas(olen, tbuff)
                  !                 put option name in response buffer
                  j = (order - 1) * lans + 1
                  CALL chrchr(olen, tbuff, tans(j))
                  nans = order
                  !                 assume no help available
                  hptr(order) = 0
               ELSE IF (id == 4) THEN
                  !                 option description
                  i = strfnd(lans + 2, zmntx1(zopcol(order), zoplin(order)), i1, cexc)
                  IF (i > 0) THEN
                     !                    ! found in Screen text, start description here
                     j = zopcol(order) + i - 1
                     zmntx1(j, zoplin(order)) = " "
                     !                    back up 1 extra space since option name has already
                     !                    been backed up one space to remove '@' character
                     j = j - 1
                  ELSE
                     !                    start description at default position after option name
                     j = zopcol(order) + lans + 1
                  END IF
                  IF (j < 78) THEN
                     !                    room to add (at least some of) the description
                     tlen = j + olen - 1
                     IF (tlen > 78) THEN
                        !                       out of space in screen buffer, need to cut it short
                        olen = olen - (tlen - 78)
                        tlen = 78
                     END IF
                     !                    make sure nothing out there to overwrite
                     i = cknblv(olen, zmntx1(j, zoplin(order)))
                     IF (i > 0) THEN
                        !                       some text out there, don't overwrite it
                        tlen = tlen - (olen - i + 2)
                        olen = olen - (olen - i + 2)
                     END IF
                     !PRH                 write (99,*) 'J,TLEN,OLEN,I',J,TLEN,OLEN,I
                     !PRH                 write (99,*) ZMNTXT(ZOPLIN(ORDER))
                     !                   room to write some text
                     IF (olen > 0) WRITE(zmntxt(zoplin(order))(j:tlen), 99001) &
                           & (tbuff(i), i = 1, olen)
                     zmnlen(zoplin(order)) = zlntxt(zmntxt(zoplin(order)))
                     !PRH                 write (99,*) 'ORDER,TLEN,LINE,COL',
                     !PRH                 1               ORDER,TLEN,ZOPLIN(ORDER),ZOPCOL(ORDER)
                     !PRH                 write (99,*) ZMNTXT(ZOPLIN(ORDER))
                     zoplen(order) = zlntxt(zmntxt(zoplin(order))(zopcol(order):tlen))
                  END IF
               ELSE IF (id == 19 .AND. zwnflg == 0) THEN
                  !                 window name for data screen
                  !                 may need to fill in delimeters
                  CALL wmsdlm(zscnop, i48, tbuff)
                  !                 now fill in screen name
                  olen = lenstr(i48, tbuff)
                  WRITE(zscnam(1:olen), 99001)(tbuff(j), j = 1, olen)
               END IF
            ELSE IF (id == 5 .OR. id == 6) THEN
               !              help
               IF (hpinit == 0) THEN
                  !                 not set externally, turn on as available command
                  CALL zstcma(1, 1)
                  !                 save rec and offset
                  IF (id == 5) THEN
                     !                    option help
                     hptr(order) = wdptcl(drec, dpos)
                  ELSE
                     !                    general help for question
                     gptr = wdptcl(drec, dpos)
                  END IF
               END IF
               !              skip to end of help text
               CALL wmsskb(wdmsfl, tlen, drec, dpos)
            ELSE IF (id == 21) THEN
               !              Screen definition of menu
               IF (rsinit == 0) THEN
                  !                 get multiple records of text
                  glen = 0
                  mlen = 0
                  !                 set I to current number of lines in menu
                  i = zmnnli
                  loop_2_1: DO
                     !                    get records until end of id information
                     i = i + 1
                     CALL wmsgte(wdmsfl, tlen, i80, drec, dpos, glen, mlen, olen, tbuff, cont)
                     !                    put screen text into AIDE text buffer
                     IF (olen == 1) THEN
                        !                       blank line
                        zmntxt(i) = " "
                        zmnlen(i) = 0
                     ELSE
                        !                       put record into screen text buffer
                        j = 78
                        CALL carvar(olen, tbuff, j, zmntxt(i))
                        !PRH                    WRITE (ZMNTXT(I),2000) (TBUFF(J),J=1,OLEN)
                        zmnlen(i) = olen
                     END IF
                     IF (cont/=1) THEN
                        !                       indicate 'screen' method being used for menu
                        scrfg = 1
                        !                       save number of lines in menu
                        zmnnli = i
                        EXIT loop_2_1
                     END IF
                  END DO loop_2_1
               ELSE
                  !                 skip this data, move to next data position
                  CALL wmsskb(wdmsfl, tlen, drec, dpos)
               END IF
            END IF
            !           move to next data position
            CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
         ELSE
            !           question terminator
            donfg = 1
         END IF
         IF (donfg/=0) THEN

            !           set options here, if previously defined
            IF (rsinit == 1) THEN
               !              options already defined, put in menu text
               !              determine column length and width
               IF (nans <= 8) THEN
                  width = 78
                  clen = nans
               ELSE
                  !                 determin number of columns
                  lclen = mod(nans, 8)
                  IF (lclen/=0) THEN
                     !                    uneven column lengths
                     ncol = int(nans / 8) + 1
                     !                    determine column lengths
                     clen = 8
                     loop_2_2: DO
                        lclen = lclen + ncol - 1
                        IF (lclen < clen) clen = clen - 1
                        IF (lclen >= clen - 1) EXIT loop_2_2
                     END DO loop_2_2
                  ELSE
                     !                    even column lengths
                     ncol = nans / 8
                     clen = 8
                  END IF
                  width = 78 / ncol
               END IF
               DO i = 1, nans
                  !                 position responses in menu text
                  zoplin(i) = mod(i - 1, clen) + zmnlni + 2 + zclen
                  zopcol(i) = 1 + width * ((i - 1) / clen) + zcwid
                  !             more lines in menu
                  IF (zoplin(i) > zmnnli) zmnnli = zoplin(i)
                  ipos = (i - 1) * lans + 1
                  WRITE(zmntxt(zoplin(i))(zopcol(i):zopcol(i) + lans - 1), 99001) &
                        & (tans(j), j = ipos, ipos + lans - 1)
                  zmnlen(zoplin(i)) = zopcol(i) + olen - 1
                  tlen = zopcol(i) + width - 1
                  IF (tlen > 78) tlen = 78
                  zoplen(i) = zlntxt(zmntxt(zoplin(i))(zopcol(i):tlen))
               END DO
            END IF

            !PRH        write (99,*) 'ZOPLIN',ZOPLIN
            !PRH        write (99,*) 'ZOPCOL',ZOPCOL
            !PRH        write (99,*) 'ZOPLEN',ZOPLEN
            !PRH        write (99,*) 'ZB1N,ZHLLEN,ZMNNLI,ZMNLEN,ZHLLIN,ZHLCOL',
            !PRH        1              ZB1N,ZHLLEN,ZMNNLI,ZMNLEN,ZHLLIN,ZHLCOL
            !PRH        write (99,*) (ZMNTXT(I),I=1,10)
            !           center menu
            CALL zcnter(zb1n, zhllen, zmnnli, zmntxt, zmnlen, zhllin, zhlcol, zclen, zcwid)
            !PRH        write (99,*) 'ZB1N,ZHLLEN,ZMNNLI,ZMNLEN,ZHLLIN,ZHLCOL',
            !PRH        1              ZB1N,ZHLLEN,ZMNNLI,ZMNLEN,ZHLLIN,ZHLCOL
            !PRH        write (99,*) (ZMNTXT(I),I=1,10)
            !           reset screen name flag
            zwnflg = 0
            EXIT loop_1_3
         END IF
      END DO loop_1_3
   END IF

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE wmsgtm


SUBROUTINE wmsgtf(wdmsfl, dsn, qnum, qflg, flname, statf, accd, fmtd, trecl)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get message file dataset file info from WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: qnum
   INTEGER, INTENT(INOUT) :: qflg
   CHARACTER(64), INTENT(OUT) :: flname
   CHARACTER(7), INTENT(OUT) :: statf
   CHARACTER(10), INTENT(OUT) :: accd
   CHARACTER(11), INTENT(OUT) :: fmtd
   INTEGER, INTENT(OUT) :: trecl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - dataset number
   !  QNUM   - question number to get
   !  QFLG   - question flag (0- file name already specified,
   !  1- ask user for file name)
   !  FLNAME - file name to be opened
   !  STATF  - file status
   !  ACCD   - file access type
   !  FMTD   - file format
   !  TRECL  - direct file record length

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: class, dind, donfg, dpos, drec, glen, i, i80, id, mlen, olen, order, qword, rdwrfg, &
         & retcod, tlen
   CHARACTER(1), DIMENSION(80) :: tbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxdv, wdnxps, wmsbcs, wmsfbc, wmsgte, wmsskb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i80 = 80
   rdwrfg = 1
   donfg = 0
   trecl = 0
   !       assume no help available
   IF (hpinit == 0) gptr = 0
   !  assume not a question
   qflg = 0
   !  init output argument file parameters
   flname = " "
   statf = "OLD    "
   accd = "SEQUENTIAL"
   fmtd = "FORMATTED  "
   trecl = 0

   !  check existence of question
   CALL wmsfbc(wdmsfl, dsn, qnum, drec, dpos, qword)

   IF (qword == 0) THEN
      !     bad question
      retcod = -40
   ELSE
      !     ok question, get details
      retcod = 0
   END IF

   IF (retcod == 0) THEN
      loop_1_2: DO
         !        get info till null reached
         !        get block control word
         dind = wdrcgo(wdmsfl, drec)
         qword = wibuff(dpos, dind)
         IF (qword > 0) THEN
            !           get parameters
            CALL wmsbcs(qword, class, id, order, tlen)
            IF (id == 7) THEN
               !              get record length from next data value
               CALL wdnxdv(wdmsfl, drec, dpos, trecl)
            ELSE IF (id <= 5 .OR. id == 19) THEN
               !              get character data and put in correct parameter
               glen = 0
               mlen = 0
               loop_2_1: DO
                  !                 read records till end of id info
                  CALL wmsgte(wdmsfl, tlen, i80, drec, dpos, glen, mlen, olen, tbuff, i)
                  IF (id == 1) THEN
                     !                    question, will be asked later, turn on QFLG
                     qflg = 1
                  ELSE IF (id == 2 .AND. qflg == 0) THEN
                     !                    file name
                     WRITE(flname, 99001)(tbuff(i), i = 1, olen)
                  ELSE IF (id == 3) THEN
                     !                    file status
                     WRITE(statf, 99001)(tbuff(i), i = 1, olen)
                  ELSE IF (id == 4) THEN
                     !                    file access
                     WRITE(accd, 99001)(tbuff(i), i = 1, olen)
                  ELSE IF (id == 5) THEN
                     !                    file format
                     WRITE(fmtd, 99001)(tbuff(i), i = 1, olen)
                  END IF
                  IF (i/=1) EXIT loop_2_1
               END DO loop_2_1
            ELSE IF (id == 6) THEN
               !              help
               !               not set externally, save rec and offset
               IF (hpinit == 0) gptr = wdptcl(drec, dpos)
               !              skip to end of help text
               CALL wmsskb(wdmsfl, tlen, drec, dpos)
            END IF
            !           move to next data position
            CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
         ELSE
            !           question terminator
            donfg = 1
         END IF
         IF (donfg/=0) EXIT loop_1_2
      END DO loop_1_2
   END IF
   !  always reset help init flag
   hpinit = 0

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(64A1)

END SUBROUTINE wmsgtf


SUBROUTINE wmsgtx(messfl, sclu, sgrp, lnflds, lscol, lflen, lftyp, lapos, limin, limax, lidef, &
      & lrmin, lrmax, lrdef, lnmhdr, hdrbuf, retcod)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get selected information about a table dataset 2d parm screen.
   !  * * * This routine is specific to the HSPF Expert System  * * *
   !  * * * program and resides here to keep AIDE common blocks * * *
   !  * * * within the same code group.                         * * *

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: sclu
   INTEGER, INTENT(IN) :: sgrp
   INTEGER, INTENT(INOUT) :: lnflds
   INTEGER, INTENT(OUT), DIMENSION(30) :: lscol
   INTEGER, INTENT(OUT), DIMENSION(30) :: lflen
   CHARACTER(1), INTENT(OUT), DIMENSION(30) :: lftyp
   INTEGER, INTENT(OUT), DIMENSION(30) :: lapos
   INTEGER, INTENT(OUT), DIMENSION(30) :: limin
   INTEGER, INTENT(OUT), DIMENSION(30) :: limax
   INTEGER, INTENT(OUT), DIMENSION(30) :: lidef
   REAL, INTENT(OUT), DIMENSION(30) :: lrmin
   REAL, INTENT(OUT), DIMENSION(30) :: lrmax
   REAL, INTENT(OUT), DIMENSION(30) :: lrdef
   INTEGER, INTENT(OUT) :: lnmhdr
   CHARACTER(1), INTENT(OUT), DIMENSION(78, 10) :: hdrbuf
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - cluster number on message file
   !  SGRP   - group number in cluster of screen
   !  LNFLDS - number of fields for this table
   !  LSCOL  - integer array of starting columns for fields
   !  LFLEN  - integer array of field lengths
   !  LFTYP  - character array of field types (I,R,C)
   !  LAPOS  - position in field type specific arrays of that type
   !  LIMIN  - integer array of minimum values for integer fields
   !  LIMAX  - integer array of maximum values for integer fields
   !  LIDEF  - integer array of defaults for integer fields
   !  LRMIN  - real array of minimum values for real fields
   !  LRMAX  - real array of maximum values for real fields
   !  LRDEF  - real array of defaults for real fields
   !  LNMHDR - number of header rows
   !  HDRBUF - character array of headers for tables
   !  RETCOD - return code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: cb
   INTEGER :: i, i0, i78
   REAL :: r0

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, wmsgtp, zipc, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i78 = 78

   i0 = 0
   r0 = 0
   cb = " "

   i = 30
   CALL zipi(i, i0, lscol)
   CALL zipi(i, i0, lflen)
   CALL zipc(i, cb, lftyp)
   CALL zipi(i, i0, lapos)
   CALL zipi(i, i0, limin)
   CALL zipi(i, i0, limax)
   CALL zipi(i, i0, lidef)
   CALL zipr(i, r0, lrmin)
   CALL zipr(i, r0, lrmax)
   CALL zipr(i, r0, lrdef)

   CALL wmsgtp(messfl, sclu, sgrp, i, retcod)

   IF (nflds > 30) THEN
      !     this should not happen for the purposes of this routine
      WRITE(99, *) "BIG PROBLEM in WMSGTX: NFLDS > 30, NFLDS =", nflds
      lnflds = 30
   ELSE
      !     use all available fields
      lnflds = nflds
   END IF

   !  fill in argument values
   DO i = 1, lnflds
      lscol(i) = scol(i)
      lflen(i) = flen(i)
      lftyp(i) = ftyp(i)
      lapos(i) = apos(i)
      limin(i) = imin(i)
      limax(i) = imax(i)
      lidef(i) = idef(i)
      lrmin(i) = rmin(i)
      lrmax(i) = rmax(i)
      lrdef(i) = rdef(i)
   END DO

   !  save number of header rows
   lnmhdr = nmhdrw
   DO i = 1, nmhdrw
      !     fill in headers
      CALL chrchr(i78, zmntx1(1, i), hdrbuf(1, i))
   END DO

END SUBROUTINE wmsgtx


SUBROUTINE wmsgtw(id, buf)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  returns window name (may have other uses later)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: id
   CHARACTER(*), INTENT(OUT) :: buf

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ID      - index of character variable to return (not yet used)
   !  BUF     - character variable

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (id > 0) buf = zscnam

END SUBROUTINE wmsgtw


SUBROUTINE wmssps(zmnnli, folen, fonam, zmntxt, line, column, length, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Determine the position within the screen text buffer
   !  of either a data field or menu option.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: zmnnli
   INTEGER, INTENT(IN) :: folen
   CHARACTER(1), INTENT(IN), DIMENSION(folen) :: fonam
   CHARACTER(78), INTENT(INOUT), DIMENSION(zmnnli) :: zmntxt
   INTEGER, INTENT(OUT) :: line
   INTEGER, INTENT(OUT) :: column
   INTEGER, INTENT(INOUT) :: length
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ZMNNLI - number of lines in screen text buffer
   !  FOLEN  - length of field/option name
   !  FONAM  - field/option name
   !  ZMNTXT - screen text buffer
   !  LINE   - line number in screen text buffer of field/option
   !  COLUMN - starting column in screen text buffer of field/option
   !  LENGTH - length of file/option
   !  RETCOD - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, olen
   CHARACTER(78) :: tmpnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL carvar

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  put character array field/option name into character variable for search
   i = 78
   CALL carvar(folen, fonam, i, tmpnam)
   !PRH       write (99,*) 'LEN,TMPNAM',FOLEN,TMPNAM(1:FOLEN)

   olen = folen
   !  look for field/option name in screen text buffer
   i = 0
   loop_1_2: DO
      !     search line by line
      i = i + 1
      !PRH  write (99,*) 'ZMNTXT(I),I=',I
      !PRH  write (99,*) ZMNTXT(I)
      j = index(zmntxt(i), tmpnam(1:folen))
      IF (tmpnam(1:1)/="@") THEN
         !        field/option being searched for does not have an @ preceeding
         IF (j <= 1) THEN
            !           match found in 1st column, cant be a real match
            j = 0
            !           make sure screen buffer has preceeding @
         ELSE IF (zmntxt(i)(j - 1:j - 1) == "@") THEN
            !           option found w/appropriate @ preceeding,
            !           back up one space to remove '@' from screen buffer
            j = j - 1
            olen = folen + 1
         ELSE
            !           this is not a real match
            j = 0
         END IF
      END IF
      IF (j > 0) THEN
         !        found the field
         line = i
         column = j
         length = olen
         zmntxt(i)(j:j + olen - 1) = " "
         j = j + olen
         IF (j < 79) THEN
            loop_2_1: DO
               !              don't look for end of field beyond width of screen buffer
               !              look for end of field
               IF (zmntxt(i)(j:j) == ".") THEN
                  !                 still in field
                  length = length + 1
                  zmntxt(i)(j:j) = " "
               ELSE
                  !                 end of field
                  j = 79
               END IF
               j = j + 1
               IF (j >= 79) EXIT loop_2_1
            END DO loop_2_1
         END IF
         i = zmnnli + 1
      END IF
      IF (i >= zmnnli) THEN

         !       never found field, error
         IF (i == zmnnli) retcod = 2
         EXIT loop_1_2
      END IF
   END DO loop_1_2

END SUBROUTINE wmssps


SUBROUTINE wmscon(wdmsfl, dsn, gnum, nflds, fdname, mxcon, oponof, onftfl, onftvl)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Fill in arrays for option type field conditionals.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: nflds
   CHARACTER(8), INTENT(IN), DIMENSION(nflds) :: fdname
   INTEGER, INTENT(IN) :: mxcon
   INTEGER, INTENT(OUT), DIMENSION(nflds) :: oponof
   INTEGER, INTENT(OUT), DIMENSION(mxcon) :: onftfl
   INTEGER, INTENT(OUT), DIMENSION(mxcon) :: onftvl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for message file
   !  DSN    - data-set (group) number on message file
   !  GNUM   - group (cluster) number on message file
   !  NFLDS  - number of fields on this screen
   !  FDNAME - array of field names
   !  MXCON  - maximum number of conditionals
   !  OPONOF - array of pointers/counters for conditional arrays for each field
   !  ONFTFL - array of target field numbers for conditionals
   !  ONFTVL - values of target fields for conditionals

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(1) :: blnk, ccomma
   CHARACTER(8) :: cfdnam
   INTEGER :: cfld, class, cont, donfg, dpos, drec, glen, i, i0, i1, i8, id, ilen, ipos, j, l, &
         & lind, lmxfld, lorder, mlen, offcnt, offptr, olen, oncnt, onptr, order, pointr, &
         & qword, rdwrfg, tlen
   INTEGER, DIMENSION(mxfld) :: loftfl, loftvl, lontfl, lontvl
   CHARACTER(1), DIMENSION(80) :: tbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: cknblv, lenstr, strfnd, wdrcgo, wopwdc

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, wdnxps, wmsbcs, wmsfbc, wmsgte, wmsskb, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i8 = 8
   rdwrfg = 1
   blnk(1) = " "
   ccomma(1) = ","
   !  set local version of max fields to remove
   !  any chance of parameter MXFLD being modified
   lmxfld = mxfld

   !  find start of screen info again
   CALL wmsfbc(wdmsfl, dsn, gnum, drec, dpos, qword)

   !  init local counters of ON and OFF conditions
   oncnt = 0
   offcnt = 0
   pointr = 1
   !  init local arrays of target field numbers and their values
   CALL zipi(lmxfld, i0, lontfl)
   CALL zipi(lmxfld, i0, loftfl)
   CALL zipi(lmxfld, i0, lontvl)
   CALL zipi(lmxfld, i0, loftvl)

   lorder = 0
   donfg = 0
   loop_1_3: DO
      !     get block control word
      lind = wdrcgo(wdmsfl, drec)
      qword = wibuff(dpos, lind)
      IF (qword > 0) THEN
         !        get parameters
         CALL wmsbcs(qword, class, id, order, tlen)
         IF (id == 22) THEN
            !           conditional information, process it
            IF (order/=lorder .AND. lorder/=0 .AND. (oncnt > 0 .OR. offcnt > 0)) THEN
               !              conditionals for new field, clean up last fields arrays
               onptr = 0
               offptr = 0
               IF (oncnt > 0) THEN
                  !                 on conditions exist,
                  !                 need to loop through local target field numbers and values
                  j = 0
                  DO i = 1, oncnt, 4
                     onftfl(pointr + j) = wopwdc(lontfl(i), lontfl(i + 1), lontfl(i + 2), lontfl(i &
                           + 3))
                     onftvl(pointr + j) = wopwdc(lontvl(i), lontvl(i + 1), lontvl(i + 2), lontvl(i &
                           + 3))
                     j = j + 1
                  END DO
                  onptr = pointr
                  pointr = pointr + int(oncnt / 4) + 1
               END IF
               IF (offcnt > 0) THEN
                  !                 off conditions exist,
                  !                 need to loop through local target field numbers and values
                  j = 0
                  DO i = 1, offcnt, 4
                     onftfl(pointr + j) = wopwdc(loftfl(i), loftfl(i + 1), loftfl(i + 2), loftfl(i &
                           + 3))
                     onftvl(pointr + j) = wopwdc(loftvl(i), loftvl(i + 1), loftvl(i + 2), loftvl(i &
                           + 3))
                     j = j + 1
                  END DO
                  offptr = pointr
                  pointr = pointr + int(offcnt / 4) + 1
               END IF
               !              now calculate word of pointers and counts for previous field
               oponof(lorder) = wopwdc(onptr, oncnt, offptr, offcnt)
               !              reset counters
               oncnt = 0
               offcnt = 0
            END IF
            lorder = order
            glen = 0
            mlen = 0
            !           get multiple records of text
            !           get records until end of id information
            10 ilen = 80
            CALL wmsgte(wdmsfl, tlen, ilen, drec, dpos, glen, mlen, olen, tbuff, cont)
            ipos = strfnd(olen, tbuff, i1, blnk) + 1
            loop_2_2: DO
               !              find start of next conditional field
               i = cknblv(olen - ipos + 1, tbuff(ipos))
               IF (i > 0) THEN
                  !                 start of another conditional field found
                  ipos = ipos + i - 1
                  !                 determine its length
                  ilen = strfnd(olen - ipos + 1, tbuff(ipos), i1, ccomma)
                  IF (ilen == 0) THEN
                     !                    no comma found, last conditional name on this record
                     ilen = olen - ipos + 1
                  ELSE
                     !                    comma found, dont include in string to search for
                     ilen = ilen - 1
                  END IF
                  l = lenstr(ilen, tbuff(ipos))
                  CALL carvar(l, tbuff(ipos), i8, cfdnam)
                  !                 look for conditional field among field names
                  cfld = 0
                  i = 0
                  loop_3_1: DO
                     i = i + 1
                     IF (cfdnam == fdname(i)) THEN
                        !                       found match
                        cfld = i
                        i = nflds
                     END IF
                     IF (i >= nflds) THEN
                        IF (cfld > 0) THEN
                           !                          field found, put into local array
                           IF (tbuff(3) == "N") THEN
                              !                             if source field is ON condition,
                              oncnt = oncnt + 1
                              lontfl(oncnt) = cfld
                              !                             check position 5 of TBUFF for value of
                              ! target field
                              IF (tbuff(5) == "N") THEN
                                 !                                then turn target field ON
                                 lontvl(oncnt) = 1
                              ELSE
                                 !                                then turn target field OFF
                                 lontvl(oncnt) = 0
                              END IF
                           ELSE
                              !                             if source field is OFF condition,
                              offcnt = offcnt + 1
                              loftfl(offcnt) = cfld
                              !                             check position 6 of TBUFF for value of
                              ! target field
                              IF (tbuff(6) == "N") THEN
                                 !                                then turn target field ON
                                 loftvl(offcnt) = 1
                              ELSE
                                 !                                then turn target field OFF
                                 loftvl(offcnt) = 0
                              END IF
                           END IF
                        END IF
                        ipos = ipos + ilen + 1
                        EXIT loop_3_1
                     END IF
                  END DO loop_3_1
               ELSE
                  !                 no more conditional fields on record
                  ipos = olen
               END IF
               IF (ipos >= olen) THEN
                  IF (cont/=1) EXIT loop_2_2
                  GOTO 10
               END IF
            END DO loop_2_2
         ELSE
            !           move to next block of info
            CALL wmsskb(wdmsfl, tlen, drec, dpos)
         END IF

         !        move to next data position
         CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, lind)
      ELSE
         !        question terminator
         donfg = 1
         IF (oncnt > 0 .OR. offcnt > 0) THEN
            !           clean up last fields arrays
            onptr = 0
            offptr = 0
            IF (oncnt > 0) THEN
               !              on conditions exist,
               !              need to loop through local target field numbers and values
               j = 0
               DO i = 1, oncnt, 4
                  onftfl(pointr + j) = wopwdc(lontfl(i), lontfl(i + 1), lontfl(i + 2), lontfl(i &
                        + 3))
                  onftvl(pointr + j) = wopwdc(lontvl(i), lontvl(i + 1), lontvl(i + 2), lontvl(i &
                        + 3))
                  j = j + 1
               END DO
               onptr = pointr
               pointr = pointr + int(oncnt / 4) + 1
            END IF
            IF (offcnt > 0) THEN
               !              off conditions exist,
               !              need to loop through local target field numbers and values
               j = 0
               DO i = 1, offcnt, 4
                  onftfl(pointr + j) = wopwdc(loftfl(i), loftfl(i + 1), loftfl(i + 2), loftfl(i &
                        + 3))
                  onftvl(pointr + j) = wopwdc(loftvl(i), loftvl(i + 1), loftvl(i + 2), loftvl(i &
                        + 3))
                  j = j + 1
               END DO
               offptr = pointr
            END IF
            !           now calculate word of pointers and counts for previous field
            oponof(lorder) = wopwdc(onptr, oncnt, offptr, offcnt)
         END IF
      END IF
      IF (donfg/=0) EXIT loop_1_3
   END DO loop_1_3

END SUBROUTINE wmscon


SUBROUTINE wmsdlm(scnopt, ilen, tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Fill in delimeters in screen name with text
   !  provided from application.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(8), INTENT(IN), DIMENSION(6) :: scnopt
   INTEGER, INTENT(IN) :: ilen
   CHARACTER(1), INTENT(INOUT), DIMENSION(ilen) :: tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SCNOPT - text provided from application to fill in delimeters
   !  ILEN   - length of string containing screen name
   !  TBUFF  - screen name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, i, i1, ipos, j, k
   CHARACTER(1), DIMENSION(8) :: ctmp
   CHARACTER(1), DIMENSION(1) :: delim

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: strfnd, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrdel, chrins, cvarar

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   delim(1) = "&"

   !  look for delimeter within window name to be filled
   cnum = 0
   loop_1_1: DO
      k = strfnd(ilen, tbuff, i1, delim)
      IF (k > 0) THEN
         !        found delimeter, remove it
         CALL chrdel(ilen, k, tbuff)
         cnum = cnum + 1
         j = zlntxt(scnopt(cnum))
         IF (j > 0) THEN
            !           string to insert
            CALL cvarar(j, scnopt(cnum), j, ctmp)
            DO i = 1, j
               ipos = k + i - 1
               !               theres room to insert character
               IF (ipos <= ilen) CALL chrins(ilen, k + i - 1, ctmp(i), tbuff)
            END DO
         END IF
      END IF
      IF (k <= 0 .OR. cnum >= 6) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE wmsdlm


SUBROUTINE wmsgfd(lfdfmt)
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get field selected information for a 2d parm screen.
   !  * * * This routine is specific to the GenScn system       * * *
   !  * * * program and resides here to keep AIDE common blocks * * *
   !  * * * within the same code group.                         * * *

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(8), INTENT(OUT), DIMENSION(30) :: lfdfmt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LFDFMT - field name

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (nflds > 30) THEN
      !     this should not happen for the purposes of this routine
      WRITE(99, *) "BIG PROBLEM in WMSGFD: NFLDS > 30, NFLDS =", nflds
      j = 30
   ELSE
      !     use all available fields
      j = nflds
   END IF

   DO i = 1, j
      lfdfmt(i) = fdfmt(i)
   END DO

END SUBROUTINE wmsgfd


SUBROUTINE wmsgpn(wdmsfl, dsn, gnum, pname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Return the PNAME values from a table dataset.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   CHARACTER(1), INTENT(OUT), DIMENSION(12, 30) :: pname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  GNUM   - group number in data set
   !  PNAME  - array of PNAMEs for fields in table

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, class, cont, dpos, drec, glen, id, ilen, mlen, olen, order, tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxdv, wdnxps, wmsbcs, wmsfbc, wmsgte, wmsskb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get first block control word for group
   CALL wmsfbc(wdmsfl, dsn, gnum, drec, dpos, bcword)
   loop_1_1: DO

      !     look through group for matching ids
      IF (bcword > 0) THEN
         !        split block control word
         CALL wmsbcs(bcword, class, id, order, tlen)
         !        do ids match
         IF (id == 20) THEN
            !           PNAME id, get the text
            ilen = 12
            glen = 0
            mlen = 0
            CALL wmsgte(wdmsfl, tlen, ilen, drec, dpos, glen, mlen, olen, pname(1, order), cont)
         ELSE
            !           ids dont match, skip to next BCWORD
            CALL wmsskb(wdmsfl, tlen, drec, dpos)
         END IF
         !        get the next block control word
         CALL wdnxdv(wdmsfl, drec, dpos, bcword)
      END IF
      IF (bcword <= 0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE wmsgpn


SUBROUTINE wmsgtv(colno, init, vtext, retcod)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get valid values for a specified field of the current
   !  parm2 screen.
   !  * * * This routine is specific to GenScn          * * *
   !  * * * and resides here to keep AIDE common blocks * * *
   !  * * * within the same code group.                 * * *

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: colno
   INTEGER, INTENT(IN) :: init
   CHARACTER(1), INTENT(OUT), DIMENSION(80) :: vtext
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  COLNO  - column number (field) to get valid/invalid values
   !  INIT   - get the first of these values
   !  VTEXT  - valid value text
   !  RETCOD - return code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   INTEGER, SAVE :: ipos

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: cb
   INTEGER :: i, iend, ilen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cb = " "
   i = 80
   CALL zipc(i, cb, vtext)

   ilen = flen(colno)
   IF (init == 1) THEN
      !     want to get the first valid/invalid value for this field
      ipos = 0
      IF (colno/=1) THEN
         !        calculate where to start in response string
         DO i = 2, colno
            ipos = ipos + (ccnt(i - 1) * flen(i - 1))
         END DO
      END IF
   END IF

   DO i = 1, ilen
      vtext(i) = rspstr(ipos + i)
   END DO

   !  calculate end of this field's responses
   iend = 0
   DO i = 1, colno
      iend = iend + (ccnt(i) * flen(i))
   END DO

   IF (ipos + ilen < iend) THEN
      !     still more to get
      ipos = ipos + ilen
      retcod = 0
   ELSE
      !     all done
      retcod = -1
   END IF

END SUBROUTINE wmsgtv


SUBROUTINE wmsgth(genptr, fptr)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get help pointers for the current parm2 screen.
   !  * * * This routine is specific to GenScn          * * *
   !  * * * and resides here to keep AIDE common blocks * * *
   !  * * * within the same code group.                 * * *

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: genptr
   INTEGER, INTENT(OUT), DIMENSION(64) :: fptr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GENPTR - pointer to general help
   !  FPTR   - pointers to field specific help

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   genptr = gptr
   DO i = 1, 64
      fptr(i) = hptr(i)
   END DO

END SUBROUTINE wmsgth
