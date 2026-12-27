!     z0util.f 2.1 9/4/91

SUBROUTINE zedt0m(Sglchr, Iret)
   USE hspf_option_field_state, ONLY: &
         opset, &
         opstno, &
         opbox, &
         opmnsl, &
         cursel
   USE hspf_hidden_field_state, ONLY: &
         numhid, &
         hidfld, &
         hidflg
   USE hspf_callback_state, ONLY: &
         cbchid, &
         cbflid, &
         cbexid
   USE hspf_screen_field_state, ONLY: &
         nflds, &
         cfld, &
         qflag, &
         fprot, &
         scol, &
         flen, &
         imin, &
         imax, &
         apos, &
         flin, &
         fdval, &
         fdinv, &
         rmin, &
         rmax, &
         dmin, &
         dmax, &
         fti, &
         ftr, &
         ftd, &
         fto, &
         ftf, &
         ftyp
   USE hspf_zcntrl_state, ONLY: &
         zerr, &
         zret, &
         zmnlen, &
         zwn2id, &
         zwn3id, &
         zgp3, &
         zmnsav, &
         zhllin, &
         zhlcol, &
         zhllen, &
         zcrlin, &
         zcrcol, &
         zmntxt, &
         zmntx1, &
         zb1f, &
         zb1n
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  perform menu selections for multiple responses

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sglchr
   INTEGER, INTENT(INOUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SGLCHR - single character exit flag,
   !  0 - stay in this routine until user exits (IRET>0)
   !  1 - return to application after each keystroke
   !  IRET   - return control code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters
   !  screen control parameters
   !  option field parameters
   !  hidden field parameters
   !  callback IDs

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   LOGICAL, SAVE :: at1, cleard
   INTEGER, SAVE :: blnkfg, dispfg
   CHARACTER(4), SAVE :: cnone
   INTEGER, SAVE :: icha, iswi

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cflhid, code, group, i, ilen, ind, iopen, itmp, iwrt, j, k, l, lfld, lgrp, mcol, &
         mrow, nfld, wndid
   CHARACTER(1) :: key
   REAL :: lmax, lmin
   CHARACTER(78) :: oldstr, string

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: fldhid, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA dispfg, blnkfg/0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, zarcmp, zbeep, zcbchr, zcbext, zcbfld, zcurmv, zdrwsc, zfilvf, zgtkyd, zipi, &
         zlimit, zljust, zlocfd, zmvmse, zopfld, zverif, zwrscr, zwrtb3, zwrtmn, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (dispfg == 0) THEN
      cnone = "none"
      at1 = .TRUE.
      cleard = .FALSE.
      icha = 0
      !     draw screen box
      CALL zdrwsc
      !     display menu
      CALL zwrtmn(ZB1f, ZB1n, 1, ZMntxt, ZMnlen)
      !     set to not display next time through
      dispfg = 1
   END IF

   IF (Sglchr == 1) THEN
      !     display current field
      i = SCol(CFld)
      CALL zwrvdr(ZMntxt(ZHllin)(i:i + FLen(CFld) - 1), ZHllin + 1, ZHlcol + 1)
      !         position cursor at end of current field (unless option field)
      IF (FTyp(CFld)/=FTo .AND. iswi == 0) ZCrcol = i + zlntxt(ZMntxt(ZHllin)(i:i + FLen(CFld) &
            - 1)) &
            + 1 + blnkfg
      blnkfg = 0
   ELSE
      !     always re-init changed value flag for regular edit mode
      icha = 0
   END IF

   ZWn3id = 0
   ZGp3 = 0
   Iret = 0
   ZRet = 0
   Loop_1_4: DO
      iswi = 0
      IF (FTyp(CFld) == FTo) THEN
         !        different instruction message for option type field
         lgrp = 95
      ELSE IF (QFlag == 0) THEN
         !        not all fields protected, 'enter data' message
         lgrp = 85
      ELSE
         !        all fields protected, 'view data' message
         lgrp = 87
      END IF
      CALL sccumv(ZCrlin, ZCrcol)
      CALL zgtkyd(lgrp, CFld, group, code)
      IF (FTyp(CFld) == FTo) THEN
         !        option type field, handle differently than numeric/character fields
         !        clear any error messages
         ZErr = 0
         CALL zopfld(group, code, Iret)
      ELSE
         !        numeric or character field
         IF (group == 1) THEN
            !           normal ascii
            i = ZHlcol + ZHllen
            IF (ZCrcol > i) THEN
               !              too far in field
               CALL zbeep
            ELSE
               !              save new character
               key = char(code)
               IF (icha == 0) THEN
                  !                 save current string
                  i = ZHlcol + ZHllen - 1
                  oldstr = ZMntxt(ZHllin)(ZHlcol:i)
                  !hnb              CALL ZLJUST (OLDSTR)
                  !                 first edit, clear whats in field
                  IF (at1) THEN
                     ZMntxt(ZHllin)(ZHlcol:i) = " "
                     cleard = .TRUE.
                  END IF
                  icha = 1
                  ZErr = 0
                  at1 = .FALSE.
               END IF
               ZMntxt(ZHllin)(ZCrcol - 1:ZCrcol - 1) = key
               !               single character mode, indicate blank entered to save it
               IF (key == " " .AND. Sglchr == 1) blnkfg = 1

               IF (FTyp(CFld) == FTi .OR. FTyp(CFld) == FTr .OR. FTyp(CFld) == FTd) THEN
                  IF ((key >= "0" .AND. key <= "9") .AND. .NOT.cleard) THEN
                     Loop_2_1: DO i = ZCrcol, (ZHlcol + ZHllen - 1)
                        IF (ZMntxt(ZHllin)(i:i)/=" ") EXIT Loop_2_1
                        ZMntxt(ZHllin)(i:i) = "0"
                     END DO Loop_2_1
                  END IF
               END IF

               i = SCol(CFld) + FLen(CFld) - 1
               CALL zwrvdr(ZMntxt(ZHllin)(ZCrcol - 1:i), ZCrlin, ZCrcol)
               ZMnlen(ZHllin) = zlntxt(ZMntxt(ZHllin))
               ZCrcol = ZCrcol + 1
            END IF
         ELSE IF (ZRet == 1) THEN
            !           trying to exit, make sure current field value is checked
            iswi = 1
         ELSE IF (group == 2 .OR. group == 3) THEN
            !           special character or cursor movement keys
            CALL zcurmv(group, code, ZHlcol, ZHllen, ZCrlin, ZCrcol, iswi, icha, ZMntxt(ZHllin), &
                  ZMnlen(ZHllin))
            IF ((ZCrcol - 1)/=ZHlcol) at1 = .FALSE.
         ELSE IF (group == 7) THEN
            !           mouse movement - what is new field
            mrow = code / 1000
            mcol = mod(code, 1000)
            CALL zmvmse(mrow, mcol, nfld)
            IF (nfld > 0) THEN
               iswi = 1
               code = -nfld
            END IF
         END IF
         !        make character response event callback
         CALL zcbchr(CBchid, CFld, ZErr)
         IF (iswi == 1 .AND. ZErr/=2) THEN
            !           switch fields
            ZErr = 0
            at1 = .TRUE.
            cleard = .FALSE.
            IF (icha == 1) THEN
               !              changed current value, check new one
               iwrt = 1
               i = SCol(CFld) + FLen(CFld) - 1
               string = ZMntxt(ZHllin)(ZHlcol:i)
               !hnb           CALL ZLJUST(STRING)
               ind = APos(CFld)
               IF (FTyp(CFld) == "I") THEN
                  !                 put integer values in reals
                  lmin = IMin(ind)
                  lmax = IMax(ind)
               ELSE IF (FTyp(CFld) == "R") THEN
                  !                 put real field ranges in local min/max/def
                  lmin = RMin(ind)
                  lmax = RMax(ind)
               ELSE IF (FTyp(CFld) == "D") THEN
                  !                 put double precision values in reals
                  lmin = REAL(DMin(ind), KIND=KIND(lmin))
                  lmax = REAL(DMax(ind), KIND=KIND(lmax))
               END IF
               IF (FTyp(CFld) == FTi .OR. FTyp(CFld) == FTr .OR. FTyp(CFld) == FTd) THEN
                  !                 may have arithmetic expression
                  !hnb
                  CALL zljust(string)
                  CALL zljust(oldstr)
                  !hnb
                  CALL zarcmp(FTyp(CFld), FLen(CFld), oldstr, string)
               END IF
               IF (FTyp(CFld) == FTf) THEN
                  !                 file type field, check file validity
                  iopen = 0
                  CALL zfilvf(CFld, iopen, string, ZErr)
               ELSE
                  !                 numeric or character field, verify validity
                  CALL zverif(FTyp(CFld), lmin, lmax, FDval(CFld), FDinv(CFld), FLen(CFld), iwrt, &
                        string, ZErr)
               END IF
               !              ok to rewrite menu text with new value
               i = SCol(CFld) + FLen(CFld) - 1
               IF (FTyp(CFld) == "C" .OR. FTyp(CFld) == "F") THEN
                  !                 character field, left justify
                  ZMntxt(ZHllin)(SCol(CFld):i) = string
               ELSE
                  !                 numeric field, right justify, clear field first
                  ZMntxt(ZHllin)(SCol(CFld):i) = " "
                  IF (zlntxt(string) > 0) THEN
                     !                    something entered in field (otherwise leave field blank)
                     j = i - zlntxt(string) + 1
                     ZMntxt(ZHllin)(j:i) = string
                  END IF
               END IF
               !               field must be correct and it isn't
               IF (ZErr/=0 .AND. FProt(CFld) == 1) ZErr = 2
               !              make field exit event callback
               CALL zcbfld(CBflid, CFld, ZErr)
               CALL zwrvdr(ZMntxt(ZHllin)(ZHlcol:i), ZHllin + 1, ZHlcol + 1)
               IF (ZErr/=0) THEN
                  !                 move back to start of this field
                  code = 0
                  !                 dont exit
                  ZRet = 0
               END IF
               !              turn change flag off
               icha = 0
            END IF
            !             locate next field(or start of this one)
            IF (ZRet == 0) CALL zlocfd(code)
         END IF
         !           limits currently displayed, make call to check for matches
         IF (ZWn2id == 8 .AND. ZRet == 0) CALL zlimit
      END IF
      IF (ZRet/=0) THEN
         !        user wants out
         IF (ZRet == 1) THEN
            !           next screen, everything filled in here?
            iwrt = 0
            i = 0
            Loop_2_3: DO
               i = i + 1
               !              check to see if current field is hidden
               cflhid = fldhid(NUmhid, HIdfld, HIdflg, i)
               IF (FTyp(i) == FTo .AND. cflhid == 0) THEN
                  !                 option field, check number of options selected for this set
                  IF (OPstno(i) == 1 .AND. OPset(i) > 0) THEN
                     !                    first field of set, check this set for min selected
                     IF (CUrsel(OPset(i)) < OPmnsl(OPset(i))) THEN
                        !                       too few options selected for this set
                        wndid = 13
                        lgrp = 97
                        CALL zwrtb3(wndid, lgrp)
                        !                       move to this field, save current field
                        lfld = CFld
                        CALL zlocfd(-i)
                        !                     moved out of this field,
                        !                     but box next to it needs highlighting
                        IF (OPbox(lfld) > 0) CALL zwrvdr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld)&
                              + 1, SCol(lfld) + 1)
                        !                       dont exit yet
                        i = NFlds + 1
                     END IF
                  END IF
               ELSE IF (cflhid == 0) THEN
                  !                 character or numeric, check value in field
                  j = FLin(i)
                  k = SCol(i) + FLen(i) - 1
                  IF (FLen(i) > 4) THEN
                     !                    use all characters of 'none' string
                     l = 4
                  ELSE
                     !                    use only FLEN characters of 'none' string
                     l = FLen(i)
                  END IF
                  itmp = index(ZMntxt(j)(SCol(i):k), cnone(1:l))
                  ilen = zlntxt(ZMntxt(j)(SCol(i):k))
                  IF ((itmp > 0 .OR. ilen == 0) .AND. FProt(i) == 1) THEN
                     !                    no value (or 'none') in this field and we wont allow it
                     wndid = 13
                     lgrp = 76
                     CALL zwrtb3(wndid, lgrp)
                     CALL zlocfd(-i)
                     i = NFlds + 1
                  END IF
                  IF (i <= NFlds) THEN
                     !                    not a null value, verify its a good one
                     ind = APos(i)
                     IF (FTyp(i) == "I") THEN
                        !                       put integer values in reals
                        lmin = IMin(ind)
                        lmax = IMax(ind)
                     ELSE IF (FTyp(i) == "R") THEN
                        !                       put real field ranges in local min/max/def
                        lmin = RMin(ind)
                        lmax = RMax(ind)
                     ELSE IF (FTyp(i) == "D") THEN
                        !                       put double precision values in reals
                        lmin = REAL(DMin(ind), KIND=KIND(lmin))
                        lmax = REAL(DMax(ind), KIND=KIND(lmax))
                     END IF
                     string = ZMntxt(j)(SCol(i):k)
                     IF (FTyp(i) == "F") THEN
                        !                       file type field, check file validity
                        iopen = 0
                        CALL zfilvf(i, iopen, string, ZErr)
                     ELSE
                        !                       numeric or character field, verify validity
                        CALL zverif(FTyp(i), lmin, lmax, FDval(i), FDinv(i), FLen(i), iwrt, &
                              string, ZErr)
                     END IF
                     IF (ZErr/=0 .AND. (FProt(i) == 1 .OR. FTyp(i) == "F")) THEN
                        !                       field must be correct and it isn't
                        IF (FTyp(i)/="F") THEN
                           !                          display message for numeric/character field
                           wndid = 13
                           lgrp = 75
                           CALL zwrtb3(wndid, lgrp)
                        END IF
                        !                       move to problem field
                        CALL zlocfd(-i)
                        i = NFlds + 1
                     END IF
                  END IF
               END IF
               IF (i >= NFlds) THEN
                  IF (i == NFlds) THEN
                     !                    all data present, may need to open files
                     i = 0
                     Loop_3_2: DO
                        !                       check for any file type fields
                        i = i + 1
                        IF (FTyp(i) == "F" .AND. fldhid(NUmhid, HIdfld, HIdflg, i) == 0) THEN
                           !                          open file by name in this field
                           k = SCol(i) + FLen(i) - 1
                           string = ZMntxt(FLin(i))(SCol(i):k)
                           iopen = 1
                           ZErr = 0
                           CALL zfilvf(i, iopen, string, ZErr)
                           IF (ZErr/=0) THEN
                              !                             couldn't open file
                              ZRet = 0
                              i = NFlds
                           END IF
                        END IF
                        IF (i >= NFlds) THEN
                           !               make screen exit event callback
                           IF (ZRet/=0) CALL zcbext(CBexid, ZErr)
                           IF (ZErr == 0) Iret = ZRet
                           EXIT Loop_3_2
                        END IF
                     END DO Loop_3_2
                  ELSE
                     !                    missing or bad data
                     ZRet = 0
                  END IF
                  EXIT Loop_2_3
               END IF
            END DO Loop_2_3
         ELSE
            !           other exits
            Iret = ZRet
         END IF
      END IF
      IF (.NOT.(Iret == 0 .AND. (Sglchr == 0 .OR. group >= 3))) THEN

         IF (Iret/=0) THEN
            !           user leaving screen for good, clear out highlignt
            i = ZHlcol + ZHllen - 1
            CALL zwrscr(ZMntxt(ZHllin)(ZHlcol:i), ZHllin + 1, ZHlcol + 1)
            !           now no active highlight
            ZHllin = 0
            !           set dont save menu
            ZMnsav = 0
            !           reset protection, box flags (option type fields), and hidden fields
            i = 0
            CALL zipi(NFlds, i, FProt)
            CALL zipi(NFlds, i, OPbox)
            NUmhid = 0
            !           set flag to display screen next time through
            dispfg = 0
         END IF
         EXIT Loop_1_4
      END IF
   END DO Loop_1_4

END SUBROUTINE zedt0m


SUBROUTINE zarcmp(Ftyp, Flen, Oldstr, String)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state, ONLY: d0min, &
         dp1min, &
         d0max
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  arithmetic compiler

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), INTENT(IN) :: Ftyp
   INTEGER, INTENT(INOUT) :: Flen
   CHARACTER(*), INTENT(IN) :: Oldstr
   CHARACTER(*), INTENT(INOUT) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FTYP   - field type
   !  FLEN   - field length
   !  OLDSTR - current string in field
   !  STRING - new string in field

   !  + + + COMMON BLOCKS + + +
   !  numeric constants

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: cd, cm, cp, cs
   INTEGER, SAVE :: iarcmp

   !  + + + LOCAL VARIABLES + + +
   !hnb      CHARACTER*1  CM,CS,CP,CD,CT,CE,CEXP,CI,STRIN1(20),LT

   CHARACTER(1) :: ce, cexp, ci, ct, lt
   REAL(KIND=REAL64) :: dtmp, dtmp2, dval
   INTEGER :: i, itmp, j, just, k, l
   REAL :: rval
   CHARACTER(1), DIMENSION(78) :: strin1
   CHARACTER(1), DIMENSION(156) :: tarr
   CHARACTER(156) :: tstr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tstr, tarr)

   !  + + + FUNCTIONS + + +
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA iarcmp/0/
   DATA cm, cs, cp, cd/"*", "-", "+", "/"/

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, carvar, decchr, dprchr, intchr

   !  + + + INPUT FORMATS + + +
   !hnb 1000  FORMAT (D10.0)

   !  + + + OUTPUT FORMATS + + +
   !hnb 2000  FORMAT (20A1)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (iarcmp == 0) THEN
      !     first time thru, need compiler delimeter
      i = 10
      CALL anprgt(i, iarcmp)
   END IF

   !hnb      JUST= 0
   dval = 0.0
   ce = char(94)
   ci = char(92)

   ct = String(1:1)
   IF (ichar(ct) == iarcmp) THEN
      !     NO need to do arithmatic compile, no action required
      !     get rid of the arith compiler spec string
      j = zlntxt(String)
      tstr = String(2:j)
      String = tstr
      ct = String(1:1)
      !     do we need the current string
      IF (ct == cm .OR. ct == cs .OR. ct == cp .OR. ct == cd .OR. ct == ce) THEN
         !        we need it
         j = zlntxt(String)
         l = zlntxt(Oldstr)
         tstr = Oldstr(1:l) // String(1:j)
         String = tstr
      END IF

      cexp = " "
      l = zlntxt(String) + 1
      j = 1
      i = 0
      Loop_1_1: DO
         i = i + 1
         ct = String(i:i)
         IF (ct == cm .OR. ct == cs .OR. ct == cp .OR. ct == cd .OR. ct == ce .OR. ct == ci .OR. i &
               == l) THEN
            IF (lt/="E" .AND. lt/="e") THEN
               !              not a number in exponential format, ok to continue
               IF (i > j) THEN
                  !                 get value of string just passed
                  !hnb              READ (STRING(J:I-1),1000,ERR=80) DTMP
                  k = i - j
                  tstr = String(j:i - 1)
                  dtmp = chrdpr(k, tarr)
                  IF (dtmp <= -D0max) THEN
                     !                    error on converting to number, use old string
                     String = Oldstr
                     EXIT Loop_1_1
                  ELSE
                     IF (dtmp <= D0min) THEN
                        !                       value is 0, don't check for NaN
                        dtmp2 = 0.0
                     ELSE
                        !                       check value for NaN
                        dtmp2 = abs((dtmp / dtmp) - 1.0)
                     END IF
                     IF (dtmp2 <= D0min) THEN
                        !                       DTMP value ok, need to do arithmetic expression
                        IF (cexp == " ") THEN
                           !                          no current expression
                           dval = dtmp
                        ELSE IF (cexp == cp) THEN
                           !                          add
                           !hnb
                           IF (dtmp > 0.0D0) THEN
                              IF ((D0max - dtmp) < dval) THEN
                                 String = Oldstr
                                 EXIT Loop_1_1
                              END IF
                           ELSE IF ((-D0max - dtmp) > dval) THEN
                              String = Oldstr
                              EXIT Loop_1_1
                           END IF
                           !hnb
                           dval = dval + dtmp
                        ELSE IF (cexp == cs) THEN
                           !                          subtract
                           !hnb
                           IF (dtmp > 0.0D0) THEN
                              IF ((-D0max + dtmp) > dval) THEN
                                 String = Oldstr
                                 EXIT Loop_1_1
                              END IF
                           ELSE IF ((D0max + dtmp) < dval) THEN
                              String = Oldstr
                              EXIT Loop_1_1
                           END IF
                           !hnb
                           dval = dval - dtmp
                        ELSE IF (cexp == cm) THEN
                           !                          multiply
                           dval = dval * dtmp
                        ELSE IF (cexp == cd) THEN
                           !                          divide
                           IF (abs(dtmp) > D0min) THEN
                              dval = dval / dtmp
                           ELSE
                              !                             divide by 0
                              dval = 0.0
                           END IF
                        ELSE IF (cexp == ce) THEN
                           !                          exponential
                           dval = dval**dtmp
                        END IF
                     END IF
                  END IF
               END IF
               !              save current expression
               cexp = ct
               j = i + 1
               IF (String(j:j) == cm) THEN
                  !                 next expression is exponiential (**)
                  cexp = ce
                  j = j + 1
                  i = i + 1
               END IF
            END IF
         END IF
         !        save current character
         lt = ct
         IF (i >= l) THEN

            IF (j > 1) THEN
               !              new string
               !hnb
               just = 1
               !hnb
               IF (Ftyp == "I") THEN
                  !                 integer
                  itmp = int(dval * DP1min)
                  CALL intchr(itmp, Flen, just, j, strin1)
               ELSE IF (Ftyp == "R") THEN
                  !                 real
                  rval = REAL(dval, KIND=KIND(rval))
                  CALL decchr(rval, Flen, just, j, strin1)
               ELSE IF (Ftyp == "D") THEN
                  !                 double precision
                  CALL dprchr(dval, Flen, just, j, strin1)
               END IF
               CALL carvar(Flen, strin1, Flen, String)
               String(Flen + 1:) = " "
               !hnb           WRITE (STRING,2000,ERR=80) (STRIN1(I),I=1,FLEN)
               !hnb           CALL ZLJUST(STRING)
            END IF

            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE zarcmp


SUBROUTINE zlocfd(Code)
   USE hspf_option_field_state, ONLY: &
         opbox
   USE hspf_screen_field_state, ONLY: nflds, &
         cfld, &
         qflag, &
         fprot, &
         scol, &
         flen, &
         flin
   USE hspf_zcntrl_state, ONLY: zret, &
         zmesfl, &
         zwn2id, &
         zhllin, &
         zhlcol, &
         zhllen, &
         zcrlin, &
         zcrcol, &
         gptr, &
         hptr, &
         zmntxt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  locate the neighbor field according to the direction of
   !  the cursor movement (arrow key interrupt)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Code

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CODE   - direction code: =1  up
   !  =2  down
   !  =3  right
   !  =4  left
   !  =13 carriage return
   !  <0  absolute field number

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters
   !  screen control parameters
   !  option field parameters

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: col, i, ilen, j, l, m, minh, minv, move, prmind, prmval, qhlp, wndid

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zhidck

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, sccumv, zlimit, zwrhlp, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Code > 0) THEN
      !     search for the closest neighbor
      IF (Code == 1) THEN
         !        up
         minv = 1000
         j = CFld
         DO i = 1, NFlds
            IF (i/=CFld .AND. zhidck(i) == 0) THEN
               !              check each field except current one
               IF (FLin(i) < FLin(CFld)) THEN
                  !                 go up
                  l = FLin(CFld) - FLin(i)
               ELSE
                  !                 go to bottom
                  l = FLin(CFld) - FLin(i) + 14
               END IF
               IF (l < minv) THEN
                  !                 new closest
                  j = i
                  minv = l
                  minh = iabs(SCol(CFld) - SCol(i))
               ELSE IF (l == minv) THEN
                  !                 might be close, check column
                  m = iabs(SCol(CFld) - SCol(i))
                  IF (m < minh) THEN
                     !                    new closest
                     j = i
                     minv = l
                     minh = iabs(SCol(CFld) - SCol(i))
                  END IF
               END IF
            END IF
         END DO
         IF (j == CFld) THEN
            !           dont change fields
            move = 0
         ELSE
            !           set up to change
            move = 2
            CFld = j
         END IF
      ELSE IF (Code == 2) THEN
         !        down
         minv = 1000
         j = CFld
         DO i = 1, NFlds
            IF (i/=CFld .AND. zhidck(i) == 0) THEN
               !              check each field except current one
               IF (FLin(i) > FLin(CFld)) THEN
                  !                 go down
                  l = FLin(i) - FLin(CFld)
               ELSE
                  !                 go to top
                  l = FLin(i) - FLin(CFld) + 14
               END IF
               IF (l < minv) THEN
                  !                 new closest
                  j = i
                  minv = l
                  minh = iabs(SCol(CFld) - SCol(i))
               ELSE IF (l == minv) THEN
                  !                 might be close, check columns
                  m = iabs(SCol(CFld) - SCol(i))
                  IF (m < minh) THEN
                     !                    new closest
                     j = i
                     minv = l
                     minh = iabs(SCol(CFld) - SCol(i))
                  END IF
               END IF
            END IF
         END DO
         IF (j == CFld) THEN
            !           dont change fields
            move = 0
         ELSE
            !           set up to change
            CFld = j
            move = 2
         END IF
      ELSE IF (Code == 3) THEN
         !        right
         j = CFld
         minh = 1000
         DO i = 1, NFlds
            !           check each field
            IF (i/=CFld .AND. zhidck(i) == 0) THEN
               !              dont check current field
               IF (FLin(i) == FLin(CFld)) THEN
                  !                 same menu record
                  IF (SCol(i) >= SCol(CFld)) THEN
                     !                    new is to right
                     l = SCol(i) - SCol(CFld)
                  ELSE
                     !                    new is to left
                     l = SCol(i) - SCol(CFld) + 78
                  END IF
                  IF (l < minh) THEN
                     !                    new closest
                     minh = l
                     j = i
                  END IF
               END IF
            END IF
         END DO
         IF (j == CFld) THEN
            !           stay in current field, just move cursor
            move = 1
         ELSE
            !           move to new field
            move = 2
            CFld = j
         END IF
      ELSE IF (Code == 4) THEN
         !        left
         j = CFld
         minh = 1000
         DO i = 1, NFlds
            !           check each field
            IF (i/=CFld .AND. zhidck(i) == 0) THEN
               !              dont check current field
               IF (FLin(i) == FLin(CFld)) THEN
                  !                 same menu record
                  IF (SCol(i) <= SCol(CFld)) THEN
                     !                    new is to left
                     l = SCol(CFld) - SCol(i)
                  ELSE
                     !                    new is to right
                     l = SCol(CFld) - SCol(i) + 78
                  END IF
                  IF (l < minh) THEN
                     !                    new closest
                     minh = l
                     j = i
                  END IF
               END IF
            END IF
         END DO
         IF (j == CFld) THEN
            !           stay in current field, just move cursor
            move = 1
         ELSE
            !           move to new field
            move = 2
            CFld = j
         END IF
      ELSE
         Loop_1_1: DO
            !           carriage return, always change fields
            !           continue looking for next unprotected field
            move = 2
            IF (CFld >= NFlds) THEN
               !              go back to first field
               CFld = 1
               !PRH           IF (NFLDS.EQ.1) THEN
               !              see if user has carriage return acting as Next command
               prmind = 9
               CALL anprgt(prmind, prmval)
               IF (prmval == 3) THEN
                  !                 yes, they do
                  ZRet = 1
                  move = 0
               END IF
               !PRH           END IF
            ELSE
               !              go to next field
               CFld = CFld + 1
            END IF
            IF (.NOT.((FProt(CFld) == 2 .AND. QFlag == 0) .OR. zhidck(CFld) == 1)) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   ELSE IF (Code < 0) THEN
      !     move to absolute field
      move = 2
      CFld = -Code
   ELSE IF (Code == 0) THEN
      !     move to start of this field
      move = 1
   END IF

   IF (move == 2) THEN
      !     move highlight and cursor, first turn off old
      i = ZHlcol + ZHllen - 1
      CALL zwrscr(ZMntxt(ZHllin)(ZHlcol:i), ZHllin + 1, ZHlcol + 1)
      ZHlcol = SCol(CFld)
      ZHllen = FLen(CFld)
      ZHllin = FLin(CFld)
      IF (OPbox(CFld) > 0) THEN
         !        1st position already inverse videoed, dont duplicate
         col = ZHlcol + 1
         ilen = ZHllen - 1
      ELSE
         !        highlight whole field
         col = ZHlcol
         ilen = ZHllen
      END IF
      IF (ilen > 0) THEN
         !        some more of field to highlight
         i = col + ilen - 1
         CALL zwrvdr(ZMntxt(ZHllin)(col:i), ZHllin + 1, col + 1)
      END IF
      !     adjust cursor position here as it is used in ZLIMIT
      ZCrlin = ZHllin + 1
      ZCrcol = ZHlcol + 1
      !     display new limits or help?
      IF (ZWn2id == 8) THEN
         !        yes, show new field's limits
         CALL zlimit
      ELSE IF (ZWn2id == 7) THEN
         !        show new help
         qhlp = 1
         wndid = 7
         CALL zwrhlp(ZMesfl, GPtr, HPtr(CFld), wndid, qhlp)
      END IF
   ELSE IF (move == 1) THEN
      !     just make cursor position adjustment
      ZCrlin = ZHllin + 1
      ZCrcol = ZHlcol + 1
   END IF

   !       move cursor to correct position
   IF (move >= 1) CALL sccumv(ZCrlin, ZCrcol)

END SUBROUTINE zlocfd


SUBROUTINE zopfld(Group, Code, Iret)
   USE hspf_option_field_state, ONLY: &
         opset, &
         opstno, &
         opbox, &
         opmxsl, &
         opsval, &
         cursel, &
         oponof, &
         onftfl, &
         onftvl
   USE hspf_hidden_field_state, ONLY: numhid, &
         hidfld, &
         hidbox, &
         hidval, &
         hidtfl, &
         hidflg
   USE hspf_callback_state, ONLY: &
         cbchid, &
         cbflid
   USE hspf_screen_field_state, ONLY: nflds, &
         cfld, &
         scol, &
         flin
   USE hspf_zcntrl_state, ONLY: mxscbf, &
         zerr, &
         zmntxt, &
         zmntx1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Handle all actions related to an option type data field.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Group
   INTEGER, INTENT(INOUT) :: Code
   INTEGER, INTENT(OUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GROUP  - specifies type of keyboard input
   !  CODE   - code specifying which key used for group type
   !  IRET   - return control code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: boxfg, i, ierr, iswi, itog, j, lfld, lgrp, lmxfld, lmxscb, lmxsel, lpos, lset, mcol,&
         mrow, nfld, offcnt, offptr, oncnt, onptr, wndid
   INTEGER, DIMENSION(4) :: loftfl, loftvl

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wopwds, zcbchr, zcbfld, zhidfd, zlocfd, zmvmse, zopoff, zopon, zwrscr, zwrtb3, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Iret = 0
   ierr = 0
   !  set local version of max fields to remove
   !  any chance of parameter MXFLD being modified
   lmxfld = MXFLD
   !  set local version of max screen buffer to remove
   !  any chance of parameter MXSCBF being modified
   lmxscb = MXSCBF

   IF (Group == 1) THEN
      !     ASCII character, treat as a toggle
      IF (ZMntx1(SCol(CFld), FLin(CFld)) == " ") THEN
         !        currently option is off, try to switch to on
         !        any conditionals for this field being on
         CALL wopwds(OPonof(CFld), onptr, oncnt, offptr, offcnt)
         IF (oncnt > 0) THEN
            !           conditions exist for this field being on
            j = 0
            DO i = 1, oncnt
               !              try to adjust for each condition
               itog = -1
               IF (mod(i, 4) == 1) THEN
                  !                 get next four conditions out of array words
                  CALL wopwds(ONftfl(onptr + j), loftfl(1), loftfl(2), loftfl(3), loftfl(4))
                  CALL wopwds(ONftvl(onptr + j), loftvl(1), loftvl(2), loftvl(3), loftvl(4))
                  !                 increment pointer position within array
                  j = j + 1
               END IF
               lpos = mod(i, 4)
               IF (lpos == 0) lpos = 4
               lfld = loftfl(lpos)
               lset = OPset(lfld)
               IF (OPbox(loftfl(lpos)) > 0) THEN
                  !                 this field needs a box highlighted next to it
                  boxfg = 1
               ELSE
                  boxfg = 0
               END IF
               IF (loftvl(lpos) == 0 .AND. ZMntx1(SCol(lfld), FLin(lfld)) == "X") THEN
                  !                 field is on and needs to be toggled off
                  IF (lset > 0) THEN
                     !                    valid set, toggle off and make adjustments for set
                     CALL zopoff(lset, OPstno(lfld), OPmxsl, lmxfld, FLin(lfld) + 1, &
                           SCol(lfld) + 1, boxfg, CUrsel(lset), OPsval, ZMntx1(SCol(lfld), &
                           FLin(lfld)))
                  ELSE
                     !                    All field, just toggle it off
                     ZMntx1(SCol(lfld), FLin(lfld)) = " "
                     IF (boxfg == 1) THEN
                        CALL zwrvdr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) + 1)
                     ELSE
                        CALL zwrscr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) + 1)
                     END IF
                  END IF
                  itog = 0
               ELSE IF (loftvl(lpos) == 1 .AND. ZMntx1(SCol(lfld), FLin(lfld)) == " ") THEN
                  !                 field is off and needs to be toggled on
                  IF (CUrsel(lset) < OPmxsl(lset)) THEN
                     !                    ok to toggle on
                     IF (lset > 0) THEN
                        !                       valid set, toggle on and make adjustments for set
                        CALL zopon(lset, OPstno(lfld), OPmxsl, lmxfld, FLin(lfld) + 1, SCol(lfld) +&
                              1,&
                              boxfg, CUrsel(lset), OPsval, ZMntx1(SCol(lfld), FLin(lfld)))
                     ELSE
                        !                       All field, just toggle it on
                        ZMntx1(SCol(lfld), FLin(lfld)) = "X"
                        IF (boxfg == 1) THEN
                           CALL zwrvdr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) +&
                                 1)
                        ELSE
                           CALL zwrscr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) +&
                                 1)
                        END IF
                     END IF
                     itog = 1
                  ELSE
                     !                    no more room to toggle on, show in instruction window
                     wndid = 13
                     lgrp = 96
                     CALL zwrtb3(wndid, lgrp)
                  END IF
               END IF
               !               field toggled, check hidden field information
               IF (NUmhid > 0 .AND. itog >= 0) CALL zhidfd(NUmhid, HIdtfl, HIdval, HIdfld, HIdbox, &
                     lmxscb, lmxfld, ZMntxt, OPbox, itog, lfld, HIdflg)
            END DO
         END IF
         IF (OPset(CFld) > 0) THEN
            !           see how many options may be selected for this set
            lmxsel = OPmxsl(OPset(CFld))
         ELSE
            !           set number is 0, must be an ALL field
            lmxsel = 0
         END IF
         !        finally try to toggle on current field
         IF (lmxsel == 1) THEN
            !           only one option allowed for this set, turn others off
            DO i = 1, NFlds
               IF (OPset(i) == OPset(CFld)) THEN
                  !                 turn it off
                  IF (OPbox(i) > 0) THEN
                     !                    this field needs a box highlighted next to it
                     boxfg = 1
                  ELSE
                     boxfg = 0
                  END IF
                  CALL zopoff(OPset(i), OPstno(i), OPmxsl, lmxfld, FLin(i) + 1, SCol(i) + 1, boxfg, &
                        CUrsel(OPset(i)), OPsval, ZMntx1(SCol(i), FLin(i)))
                  IF (NUmhid > 0) THEN
                     !                    check hidden field information
                     itog = 0
                     CALL zhidfd(NUmhid, HIdtfl, HIdval, HIdfld, HIdbox, lmxscb, lmxfld, ZMntxt, &
                           OPbox, itog, i, HIdflg)
                  END IF
               END IF
            END DO
            !           now turn on the field the user selected
            lset = OPset(CFld)
            CALL zopon(lset, OPstno(CFld), OPmxsl, lmxfld, FLin(CFld) + 1, SCol(CFld) + 1, boxfg, &
                  CUrsel(lset), OPsval, ZMntx1(SCol(CFld), FLin(CFld)))
            !           current number selected will always be 1
            CUrsel(lset) = 1
            IF (NUmhid > 0) THEN
               !              check hidden field information
               itog = 1
               CALL zhidfd(NUmhid, HIdtfl, HIdval, HIdfld, HIdbox, lmxscb, lmxfld, ZMntxt, OPbox, &
                     itog, CFld, HIdflg)
            END IF
            !           need to highlight current field
            CALL zwrvdr(ZMntx1(SCol(CFld), FLin(CFld)), FLin(CFld) + 1, SCol(CFld) + 1)
            !           multiple selections allowed, need to check conditionals
         ELSE IF (ierr == 0) THEN
            !           ok so far
            IF (OPset(CFld) <= 0) THEN
               !              All field, just indicate in screen text
               ZMntx1(SCol(CFld), FLin(CFld)) = "X"
               !              see if theres room in this set for another option to be on
            ELSE IF (CUrsel(OPset(CFld)) < OPmxsl(OPset(CFld))) THEN
               !              ok to toggle on
               CALL zopon(OPset(CFld), OPstno(CFld), OPmxsl, lmxfld, FLin(CFld) + 1, &
                     SCol(CFld) + 1, boxfg, CUrsel(OPset(CFld)), OPsval, &
                     ZMntx1(SCol(CFld), FLin(CFld)))
               IF (NUmhid > 0) THEN
                  !                 field toggled, check hidden field information
                  itog = 1
                  CALL zhidfd(NUmhid, HIdtfl, HIdval, HIdfld, HIdbox, lmxscb, lmxfld, ZMntxt, &
                        OPbox, itog, CFld, HIdflg)
               END IF
            ELSE
               !              no more room to toggle on, show in instruction window
               wndid = 13
               lgrp = 96
               CALL zwrtb3(wndid, lgrp)
            END IF
            !           need to highlight current field
            CALL zwrvdr(ZMntx1(SCol(CFld), FLin(CFld)), FLin(CFld) + 1, SCol(CFld) + 1)
         END IF
      ELSE
         !        currently option is on, try to switch to off
         IF (OPset(CFld) > 0) THEN
            !           start by toggling off current field
            CALL zopoff(OPset(CFld), OPstno(CFld), OPmxsl, lmxfld, FLin(CFld) + 1, SCol(CFld) + 1, &
                  boxfg, CUrsel(OPset(CFld)), OPsval, ZMntx1(SCol(CFld), FLin(CFld)))
         ELSE
            !           All field, just turn off on screen
            ZMntx1(SCol(CFld), FLin(CFld)) = " "
         END IF
         !        need to highlight current field
         CALL zwrvdr(ZMntx1(SCol(CFld), FLin(CFld)), FLin(CFld) + 1, SCol(CFld) + 1)
         IF (NUmhid > 0) THEN
            !           field toggled, check hidden field information
            itog = 0
            CALL zhidfd(NUmhid, HIdtfl, HIdval, HIdfld, HIdbox, lmxscb, lmxfld, ZMntxt, OPbox, &
                  itog, CFld, HIdflg)
         END IF
         !        any conditionals for this field being off
         CALL wopwds(OPonof(CFld), onptr, oncnt, offptr, offcnt)
         IF (offcnt > 0) THEN
            !           conditions exist for this field being on
            j = 0
            DO i = 1, offcnt
               !              try to adjust for each condition
               itog = -1
               IF (mod(i, 4) == 1) THEN
                  !                 get next four conditions out of array words
                  CALL wopwds(ONftfl(offptr + j), loftfl(1), loftfl(2), loftfl(3), loftfl(4))
                  CALL wopwds(ONftvl(offptr + j), loftvl(1), loftvl(2), loftvl(3), loftvl(4))
                  !                 increment pointer position within array
                  j = j + 1
               END IF
               lpos = mod(i, 4)
               IF (lpos == 0) lpos = 4
               lfld = loftfl(lpos)
               lset = OPset(lfld)
               IF (OPbox(loftfl(lpos)) > 0) THEN
                  !                 this field needs a box highlighted next to it
                  boxfg = 1
               ELSE
                  boxfg = 0
               END IF
               IF (loftvl(lpos) == 0 .AND. ZMntx1(SCol(lfld), FLin(lfld)) == "X") THEN
                  !                 field is on and needs to be toggled off
                  IF (lset > 0) THEN
                     !                    valid set, toggle off and make adjustments for set
                     CALL zopoff(lset, OPstno(lfld), OPmxsl, lmxfld, FLin(lfld) + 1, &
                           SCol(lfld) + 1, boxfg, CUrsel(lset), OPsval, &
                           ZMntx1(SCol(lfld), FLin(lfld)))
                  ELSE
                     !                    All field, just toggle it off
                     ZMntx1(SCol(lfld), FLin(lfld)) = " "
                     IF (boxfg == 1) THEN
                        CALL zwrvdr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) + 1)
                     ELSE
                        CALL zwrscr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) + 1)
                     END IF
                  END IF
                  itog = 0
               ELSE IF (loftvl(lpos) == 1 .AND. ZMntx1(SCol(lfld), FLin(lfld)) == " ") THEN
                  !                 field is off and needs to be toggled on
                  IF (CUrsel(lset) < OPmxsl(lset)) THEN
                     !                    ok to toggle on
                     IF (lset > 0) THEN
                        !                       valid set, toggle on and make adjustments for set
                        CALL zopon(lset, OPstno(lfld), OPmxsl, lmxfld, FLin(lfld) + 1, SCol(lfld) +&
                              1,&
                              boxfg, CUrsel(lset), OPsval, ZMntx1(SCol(lfld), FLin(lfld)))
                     ELSE
                        !                       All field, just toggle it on
                        ZMntx1(SCol(lfld), FLin(lfld)) = "X"
                        IF (boxfg == 1) THEN
                           CALL zwrvdr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) +&
                                 1)
                        ELSE
                           CALL zwrscr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld) +&
                                 1)
                        END IF
                     END IF
                     itog = 1
                  ELSE
                     !                    no more room to toggle on, show in instruction window
                     wndid = 13
                     lgrp = 96
                     CALL zwrtb3(wndid, lgrp)
                  END IF
               END IF
               !               field toggled, check hidden field information
               IF (NUmhid > 0 .AND. itog >= 0) CALL zhidfd(NUmhid, HIdtfl, HIdval, HIdfld, HIdbox, &
                     lmxscb, lmxfld, ZMntxt, OPbox, itog, lfld, HIdflg)
            END DO
         END IF
      END IF
      !     make character event callback
      CALL zcbchr(CBchid, CFld, ZErr)
   ELSE IF ((Group == 2 .AND. (Code == 9 .OR. Code == 13)) .OR. &
            (Group == 3 .AND. (Code >= 1 .AND. Code <= 4)) .OR. (Group == 7)) THEN
      !     carriage return or arrow keys or mouse, change fields
      IF (Group == 7) THEN
         !        mouse movement - what is new field
         iswi = 0
         mrow = Code / 1000
         mcol = mod(Code, 1000)
         CALL zmvmse(mrow, mcol, nfld)
         IF (nfld > 0) THEN
            iswi = 1
            Code = -nfld
         END IF
      ELSE
         !        others mean switch
         iswi = 1
      END IF
      IF (iswi == 1) THEN
         !        save original field number in case box needs highlighting for it
         lfld = CFld
         CALL zlocfd(Code)
         !           moved out of this field, but box next to it needs highlighting
         IF (OPbox(lfld) > 0) CALL zwrvdr(ZMntx1(SCol(lfld), FLin(lfld)), FLin(lfld) + 1, SCol(lfld&
               ) &
               + 1)
         !        make field exit event callback
         CALL zcbfld(CBflid, lfld, ZErr)
      END IF
   END IF

END SUBROUTINE zopfld


SUBROUTINE zopoff(Lset, Lfld, Maxsel, Lmxfld, Line, Col, Boxfg, Cursel, Opsval, Scrtxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Toggle off option type field LFLD and
   !  adjust selected options array appropriately.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lset
   INTEGER, INTENT(IN) :: Lfld
   INTEGER, INTENT(IN), DIMENSION(Lset) :: Maxsel
   INTEGER, INTENT(IN) :: Lmxfld
   INTEGER, INTENT(IN) :: Line
   INTEGER, INTENT(IN) :: Col
   INTEGER, INTENT(IN) :: Boxfg
   INTEGER, INTENT(INOUT) :: Cursel
   INTEGER, INTENT(INOUT), DIMENSION(Lmxfld) :: Opsval
   CHARACTER(1), INTENT(INOUT) :: Scrtxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LSET   - current set number of option fields
   !  LFLD   - field number within set to be toggled off
   !  MAXSEL - maximum number of options to select for this set
   !  LMXFLD - maximum number of data fields
   !  LINE   - line number on screen of option being changed
   !  COL    - column number on screen of option being changed
   !  BOXFG  - flag indicating box to be highlighted next to field
   !  0 - no highlighted box, 1 - highlight box
   !  CURSEL - current number of options selected for this set
   !  OPSVAL - array of option field numbers currently selected
   !  SCRTXT - character on screen being changed to blank

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, offset

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  determine offset within option selected array for this field
   offset = 0
   IF (Lset > 1) THEN
      !     determine offset within options selected array
      DO i = 1, Lset - 1
         offset = offset + Maxsel(i)
      END DO
   END IF

   !  adjust number of options selected
   Cursel = Cursel - 1

   !  adjust options selected array
   i = 0
   Loop_1_1: DO
      !     check each value of the option selected array for this set
      i = i + 1
      IF (Opsval(offset + i) == Lfld) THEN
         !        option found to toggle off
         Opsval(offset + i) = 0
         IF (i < Maxsel(Lset)) THEN
            !           adjust rest of option selected array
            DO j = i, Maxsel(Lset) - 1
               Opsval(offset + j) = Opsval(offset + j + 1)
            END DO
            Opsval(offset + Maxsel(Lset)) = 0
         END IF
         i = Maxsel(Lset)
      END IF
      IF (i >= Maxsel(Lset)) THEN

         !        update screen text
         Scrtxt = " "
         IF (Boxfg == 1) THEN
            !           highlight this character
            CALL zwrvdr(Scrtxt, Line, Col)
         ELSE
            !           just write text to screen
            CALL zwrscr(Scrtxt, Line, Col)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE zopoff


SUBROUTINE zopon(Lset, Lfld, Maxsel, Lmxfld, Line, Col, Boxfg, Cursel, Opsval, Scrtxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Toggle on option type field LFLD and
   !  adjust selected options array appropriately.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lset
   INTEGER, INTENT(IN) :: Lfld
   INTEGER, INTENT(IN), DIMENSION(Lset) :: Maxsel
   INTEGER, INTENT(IN) :: Lmxfld
   INTEGER, INTENT(IN) :: Line
   INTEGER, INTENT(IN) :: Col
   INTEGER, INTENT(IN) :: Boxfg
   INTEGER, INTENT(INOUT) :: Cursel
   INTEGER, INTENT(INOUT), DIMENSION(Lmxfld) :: Opsval
   CHARACTER(1), INTENT(INOUT) :: Scrtxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LSET   - current set number of option fields
   !  LFLD   - field number within set to be toggled on
   !  MAXSEL - maximum number of options to select for this set
   !  LMXFLD - maximum number of data fields
   !  LINE   - line number on screen of option being changed
   !  COL    - column number on screen of option being changed
   !  BOXFG  - flag indicating box to be highlighted next to field
   !  0 - no highlighted box, 1 - highlight box
   !  CURSEL - current number of options selected for this set
   !  OPSVAL - array of option field numbers currently selected
   !  SCRTXT - character on screen being changed to blank

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, offset

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  determine offset within option selected array for this field
   offset = 0
   IF (Lset > 1) THEN
      !     determine offset within options selected array
      DO i = 1, Lset - 1
         offset = offset + Maxsel(i)
      END DO
   END IF

   !  adjust number of options selected
   Cursel = Cursel + 1

   !  adjust options selected array
   i = 0
   Loop_1_1: DO
      !     find appropriate position in array for option toggled on
      i = i + 1
      IF (Opsval(offset + i) <= 0) THEN
         !        no value in this spot, put current option in this spot
         Opsval(offset + i) = Lfld
         i = Maxsel(Lset)
         !        see if current option should get inserted here
      ELSE IF (Lfld < Opsval(offset + i)) THEN
         !        found position in array to put this field
         DO j = Maxsel(Lset), i + 1, -1
            Opsval(offset + j) = Opsval(offset + j - 1)
         END DO
         Opsval(offset + i) = Lfld
         i = Maxsel(Lset)
      END IF
      IF (i >= Maxsel(Lset)) THEN

         !        update screen text
         Scrtxt = "X"
         IF (Boxfg == 1) THEN
            !           highlight this character
            CALL zwrvdr(Scrtxt, Line, Col)
         ELSE
            !           just write text to screen
            CALL zwrscr(Scrtxt, Line, Col)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE zopon


SUBROUTINE zhidfd(Numhid, Hidtfl, Hidval, Hidfld, Hidbox, Lmxscb, Lmxfld, Zmntxt, Opbox, Itog, &
      Lfld, Hidflg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check to see if any field should be hidden or shown (unhidden)
   !  based on the value of the option field just toggled.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Numhid
   INTEGER, INTENT(IN), DIMENSION(Numhid) :: Hidtfl
   INTEGER, INTENT(IN), DIMENSION(Numhid) :: Hidval
   INTEGER, INTENT(IN), DIMENSION(Numhid) :: Hidfld
   INTEGER, DIMENSION(Numhid), INTENT(IN) :: Hidbox
   INTEGER, INTENT(IN) :: Lmxscb
   INTEGER, INTENT(IN) :: Lmxfld
   CHARACTER(78), DIMENSION(Lmxscb), INTENT(IN) :: Zmntxt
   INTEGER, DIMENSION(Lmxfld), INTENT(IN) :: Opbox
   INTEGER, INTENT(IN) :: Itog
   INTEGER, INTENT(IN) :: Lfld
   INTEGER, INTENT(INOUT), DIMENSION(Numhid) :: Hidflg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NUMHID - number of hidden fields
   !  HIDTFL - array of trigger field numbers to hide specified field
   !  HIDVAL - array of values of trigger field to hide specified field
   !  HIDFLD - array of field numbers being hidden
   !  HIDBOX - box defining screen text to be hidden
   !  LMXSCB - max number of lines in screen text buffer
   !  LMXFLD - max number of data fields
   !  ZMNTXT - screen text
   !  OPBOX  - array indicating whether or not highlight box is in use
   !  ITOG   - current value of field just toggled
   !  LFLD   - field number of field just toggled
   !  HIDFLG - flag indicating whether or not field is currently hidden

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(78) :: blnk
   INTEGER :: col, hidclh, hidcll, hidrwh, hidrwl, i, j, line

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp, wopwds, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   blnk = " "

   DO i = 1, Numhid
      !     check for each hidden field
      IF (Hidtfl(i) == Lfld) THEN
         !        found trigger field, get row and column numbers to hide
         CALL wopwds(Hidbox(i), hidrwl, hidcll, hidrwh, hidclh)
         IF (Hidval(i) == Itog .AND. Hidflg(i) == 0) THEN
            !           trigger value matches current value and field is not hidden,
            !           time to hide it
            DO j = hidrwl, hidrwh
               !              blank out area on screen
               CALL zwrscr(blnk(hidcll:hidclh), j + 1, hidcll + 1)
            END DO
            Hidflg(i) = 1
         ELSE IF (Hidval(i)/=Itog .AND. Hidflg(i) == 1) THEN
            !           trigger value doesn't match current value and field is hidden,
            !           time to show (unhide) it
            DO j = hidrwl, hidrwh
               !              fill in area on screen with screen text
               CALL zwrscr(Zmntxt(j)(hidcll:hidclh), j + 1, hidcll + 1)
            END DO
            IF (Opbox(Hidfld(i)) > 0) THEN
               !              highlight this character
               CALL wdptsp(Opbox(Hidfld(i)), line, col)
               CALL zwrvdr(Zmntxt(line)(col:col), line + 1, col + 1)
            END IF
            Hidflg(i) = 0
         END IF
      END IF
   END DO

END SUBROUTINE zhidfd


FUNCTION zhidck(Cfld)
   USE hspf_hidden_field_state, ONLY: &
         numhid, &
         hidfld, &
         hidflg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Determine whether or not a field is hidden, thus
   !  indicating whether or not user may move into the field.
   !  ZHIDCK = 0 if field is not hidden or = 1 if field is hidden.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cfld

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CFLD   - current field being checked

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  hidden field parameters

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +
   INTEGER :: zhidck

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 0
   IF (NUmhid > 0) THEN
      !     hidden fields exist
      DO j = 1, NUmhid
         !           this field is currently hidden
         IF (HIdfld(j) == Cfld .AND. HIdflg(j) == 1) i = 1
      END DO
   END IF

   zhidck = i

END FUNCTION zhidck


SUBROUTINE q1init(Messfl, Sclu, Sgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set values in common for a 1-dimensional data screen
   !  from information off the message file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - cluster number on message file
   !  SGRP   - group number on message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, retcod

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsgtp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wmsgtp(Messfl, Sclu, Sgrp, i, retcod)

   IF (retcod/=0) THEN
      !     problem reading parms, echo to ERROR.FIL
      WRITE(99, *) "Problem reading information from message file."
      WRITE(99, *) "MESSFL,SCLU,SGRP,RETCOD", Messfl, Sclu, Sgrp, retcod
   END IF

END SUBROUTINE q1init


SUBROUTINE q1edit(Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Edit screen of 1-dimensional data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IRET   - value of user exit command

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sglchr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zedt0m

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  perform data screen editing without single character exit
   sglchr = 0
   CALL zedt0m(sglchr, Iret)

END SUBROUTINE q1edit


! SUBROUTINE q1edsc is unused by hspf90 and was moved to 'unused_by_hspf90/Z0UTIL.F90'


SUBROUTINE zfilvf(Ffld, Iopen, String, Ierr)
   USE hspf_screen_field_state, ONLY: nflds, &
         scol, &
         flen, &
         apos, &
         flin, &
         fdval, &
         zfilun, &
         ftyp, &
         fdfmt
   USE hspf_zcntrl_state, ONLY: mxrsln, &
         zmntxt, &
         rspstr, &
         zmntx1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check validity of file name entered in a file type data field.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ffld
   INTEGER, INTENT(IN) :: Iopen
   CHARACTER(78), INTENT(INOUT) :: String
   INTEGER, INTENT(INOUT) :: Ierr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FFLD   - field number for this file
   !  IOPEN  - open file flag,
   !  0 - don't open, just check validity of file
   !  1 - open file, store unit number in common
   !  STRING - character variable containing file name entered
   !  IERR   - error code, non-zero indicates problems

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: cacces
   CHARACTER(11) :: cform
   CHARACTER(8) :: chapnd, chovwr, tmpstr
   CHARACTER(7) :: cstat
   CHARACTER(64) :: fname, wrkdir
   CHARACTER(120) :: fsptxt
   INTEGER :: i, ifl, ilen, imatch, ios, ipos, irecl, j, lopen, namlen, nfiles, nfld, olen, &
         retcod, sgrp, wdmflg, wndid
   INTEGER, DIMENSION(3) :: ioerr
   LOGICAL :: lexist
   CHARACTER(80) :: names
   CHARACTER(1), DIMENSION(MXRSLN) :: strmat
   CHARACTER(1), DIMENSION(8) :: tmpst1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tmpst1, tmpstr)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, ckfspc, fspars, getfun, ioeset, qfclos, qfdprs, qupcas, wdbopn, wdflcl, &
         wmspis, zwrtb3

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   chovwr = "OVERWRIT"
   chapnd = "APPEND  "
   lopen = 0

   !  set file specifications defaults
   cstat = "OLD"
   cacces = "SEQUENTIAL"
   cform = "FORMATTED"
   irecl = 0
   wdmflg = 0
   namlen = 0
   wndid = 13

   IF (FDval(Ffld) > 0) THEN
      !     determine offset position and length of file specs in response buffer
      CALL wmspis(FDval(Ffld), ipos, ilen)
      !     put specs from buffer into file specs string
      i = 120
      CALL carvar(ilen, RSpstr(ipos), i, fsptxt)
      CALL fspars(fsptxt, cstat, cacces, cform, irecl, names, wdmflg, retcod)
      namlen = zlntxt(names)
   END IF

   !  assume no match
   imatch = 0
   fname = String(1:64)
   ilen = zlntxt(String)
   IF (ilen > 0 .OR. namlen > 0) THEN
      !     name entered and/or specs defined, check for match
      ifl = 0
      IF (cstat/="OLD") THEN
         !        file entered may not exist
         INQUIRE(FILE=fname, EXIST=lexist)
         IF (.NOT.lexist) THEN
            !           file doesn't exist, create temporary version for checking
            i = 1
            CALL getfun(i, ifl)
            OPEN(UNIT = ifl, FILE=fname, STATUS="NEW", ERR=10)
            GOTO 50
            !           problem opening file
            10 ifl = 0
         END IF
      END IF
      !     check for match to file specifications
      !     looking for unique match, add to length to indicate so
      50 ilen = ilen + 1
      CALL ckfspc(ilen, String, namlen, names, MXRSLN, FLen(Ffld), olen, nfiles, strmat)
      IF (ifl/=0) THEN
         !        temp file opened, close and delete it
         i = 1
         CALL qfclos(ifl, i)
      END IF
      IF (nfiles == 1) THEN
         !        unique match found
         imatch = 1
         !        fill in full file name, separate into directory and file name
         CALL qfdprs(String, wrkdir, fname)
         i = zlntxt(wrkdir)
         !           include working directory
         IF (i > 0) String = wrkdir(1:i)
         !        put full name of matching file into string
         j = 78
         ilen = lenstr(j, strmat)
         CALL carvar(ilen, strmat, 78 - i, String(i + 1:78))
         fname = String(1:64)
      END IF
   END IF

   IF (imatch == 1) THEN
      !     name is ok, check validity of file
      IF (cstat == "NEW" .AND. Iopen == 0) THEN
         !        for new file, only check existence
         INQUIRE(FILE=fname, EXIST=lexist)
         IF (lexist) THEN
            !           file exists, problem if overwrite not allowed
            ios = 1
            CALL ioeset(ios, ioerr)
            ios = ioerr(1)
         ELSE
            !           doesn't exist, should open ok
            ios = 0
         END IF
      ELSE
         !        for old file (or actual open), see if file opens using full specs
         i = 1
         CALL getfun(i, ifl)
         IF (cacces == "DIRECT    ") THEN
            !           open for direct access files
            IF (cstat == "SCRATCH") THEN
               OPEN(UNIT = ifl, ACCESS=cacces, STATUS=cstat, RECL=irecl, FORM=cform, IOSTAT=ios)
            ELSE IF (wdmflg == 1) THEN
               !              WDM file, use special routine to open
               IF (cstat == "NEW") THEN
                  i = 2
               ELSE
                  i = 0
               END IF
               CALL wdbopn(ifl, fname, i, retcod)
               IF (retcod/=0) THEN
                  !                 problem opening WDM file, IOS is -RETCOD
                  ios = -retcod
                  wdmflg = 0
               ELSE
                  !                 WDM file opened ok
                  ios = 0
               END IF
            ELSE
               OPEN(UNIT = ifl, FILE=fname, ACCESS=cacces, STATUS=cstat, RECL=irecl, FORM=cform, &
                     IOSTAT=ios)
            END IF
            !           open for sequential files
         ELSE IF (cstat == "SCRATCH") THEN
            OPEN(UNIT = ifl, ACCESS=cacces, STATUS=cstat, FORM=cform, IOSTAT=ios)
         ELSE
            OPEN(UNIT = ifl, FILE=fname, ACCESS=cacces, STATUS=cstat, FORM=cform, IOSTAT=ios)
         END IF
         !           file was opened, but only temporarily
         IF (ios == 0 .AND. Iopen == 0) lopen = 1
      END IF
      IF (ios/=0) THEN
         !        couldn't open file, problem
         Ierr = 1
         CALL ioeset(ios, ioerr)
         IF (ios == ioerr(1) .AND. Ffld < NFlds) THEN
            !           file exists and STATUS='NEW', see if overwrite is ok
            nfld = Ffld + 1
            !           is next field an overwrite? field
            tmpstr = FDfmt(nfld)
            i = 8
            CALL qupcas(i, tmpst1)
            IF (index(tmpstr, "OVER") > 0) THEN
               !              it is an overwrite field
               IF (FTyp(nfld) == "O") THEN
                  !                 option type field, check toggle value
                  IF (ZMntx1(SCol(nfld), FLin(nfld)) == "X") THEN
                     !                    overwrite? option field is on, file ok to open
                     Ierr = 0
                     cstat = "OLD"
                  ELSE
                     !                    overwrite allowed, but not currently toggled ON
                     sgrp = 110
                     CALL zwrtb3(wndid, sgrp)
                  END IF
               ELSE IF (FTyp(nfld) == "C") THEN
                  !                 character type field, check response value
                  IF (index(ZMntxt(FLin(nfld))(SCol(nfld):SCol(nfld) + &
                        FLen(nfld) - 1), chovwr) > 0) THEN
                     !                    user wants to overwrite file, ok to open
                     Ierr = 0
                     cstat = "OLD"
                  ELSE IF (index(ZMntxt(FLin(nfld))(SCol(nfld):SCol(nfld) + &
                           FLen(nfld) - 1), chapnd) > 0) THEN
                     !                    user wants to append to file, ok to open
                     Ierr = 0
                     cstat = "OLD"
                     cacces = "APPEND"
                  ELSE
                     !                    overwrite or append allowed, but not currently set to do
                     ! so
                     sgrp = 111
                     CALL zwrtb3(wndid, sgrp)
                  END IF
               END IF
               IF (Ierr == 0) THEN
                  !                 trying to overwrite or append to file
                  IF (Iopen/=1) THEN
                     !                    ok for now
                     ios = 0
                     !                    try opening file with overwrite or append specs
                  ELSE IF (cacces == "DIRECT    ") THEN
                     OPEN(UNIT = ifl, FILE=fname, ACCESS=cacces, STATUS=cstat, RECL=irecl, &
                           FORM=cform, IOSTAT=ios)
                  ELSE
                     OPEN(UNIT = ifl, FILE=fname, ACCESS=cacces, STATUS=cstat, FORM=cform, &
                           IOSTAT=ios)
                  END IF
                  IF (ios/=0) THEN
                     !                    some other problem
                     sgrp = 115
                     CALL zwrtb3(wndid, sgrp)
                  END IF
               END IF
            ELSE
               !              overwrite or append not allowed, problem
               sgrp = 112
               CALL zwrtb3(wndid, sgrp)
            END IF
         ELSE IF (ios == ioerr(2)) THEN
            !           file does not exist and STATUS='OLD'
            sgrp = 113
            CALL zwrtb3(wndid, sgrp)
         ELSE IF (ios == ioerr(3)) THEN
            !           file currently in use
            sgrp = 114
            CALL zwrtb3(wndid, sgrp)
         ELSE
            !           some other problem
            sgrp = 115
            CALL zwrtb3(wndid, sgrp)
         END IF
      END IF
   ELSE
      !     name doesn't match any of those listed in specs
      Ierr = 1
      sgrp = 116
      CALL zwrtb3(wndid, sgrp)
   END IF

   IF (ios == 0) THEN
      !     file opens ok
      IF (lopen == 1) THEN
         !        checked validity of file name by opening, close it for now
         IF (wdmflg == 0) THEN
            !           normal close
            i = 0
            CALL qfclos(ifl, i)
         ELSE
            !           close WDM file with special routine
            CALL wdflcl(ifl, retcod)
            !           return unit number to available file unit numbers
            i = 2
            CALL getfun(i, ifl)
         END IF
      ELSE IF (Iopen == 1) THEN
         !        assign unit number to common variable
         i = APos(Ffld)
         ZFilun(i) = ifl
      END IF
   END IF

END SUBROUTINE zfilvf


FUNCTION fldhid(Numhid, Hidfld, Hidflg, Ifld)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Function returns whether or not a field is currently hidden.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Numhid
   INTEGER, INTENT(IN), DIMENSION(*) :: Hidfld
   INTEGER, INTENT(IN), DIMENSION(*) :: Hidflg
   INTEGER, INTENT(IN) :: Ifld

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NUMHID - number of hidden fields
   !  HIDFLD - array of field numbers which are hidden
   !  HIDFLG - array of status of hidden fields
   !  0 - field is currently not hidden
   !  1 - field is currently hidden
   !  IFLD   - field number being check to see if it is hidden

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cflhid, i

   !  + + + FUNCTIONS + + +
   INTEGER :: fldhid

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cflhid = 0
   IF (Numhid > 0) THEN
      !     hidden fields exist, see if current field is hidden
      DO i = 1, Numhid
         !        check through potentially hidden fields for match
         !           this field is currently hidden
         IF (Hidfld(i) == Ifld .AND. Hidflg(i) == 1) cflhid = 1
      END DO
   END IF

   fldhid = cflhid

END FUNCTION fldhid
