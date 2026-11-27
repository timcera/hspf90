!     z1util.f 2.1 9/4/91

SUBROUTINE zedit1(Nrow, Iret)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  To perform menu selection for given template file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(INOUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NROW   - number of rows of data
   !  IRET   - return control code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   LOGICAL :: at1, cleard, error
   CHARACTER(4) :: cnone
   INTEGER :: code, erow, fdinvi, fdvali, finc, fleni, fproti, group, i, icha, ilen, iopen, iswi, &
         & itmp, iwrt, j, ji, k, l, lgrp, m, mi, mnrow, n, ni, pcol, rinc, rowndx, tfld, trow, &
         & wndid
   CHARACTER(1) :: ftypi, key
   CHARACTER(78) :: oldstr, os1, os2, os3, string, tmpstr
   REAL :: rtmax, rtmin, rtmp, rtmp1

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, zarcmp, zbeep, zcurmv, zdrwsc, zfilvf, zgtkyd, zipi, zlimit, zljust, zlocar, &
         & zstcma, zverif, zwrscr, zwrtb3, zwrtmn, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cnone = "none"
   DTrwf = CRow
   WInflg = 0
   !  set total number of lines in screen text
   ZMnnli = NMhdrw + Nrow
   DO i = 1, Nrow
      !     set screen text length for all data rows
      ZMnlen(NMhdrw + i) = zlntxt(ZMntxt(NMhdrw + i))
   END DO

   !  draw screen box
   CALL zdrwsc

   !  display menu
   CALL zwrtmn(ZB1f, ZB1n, 1, ZMntxt, ZMnlen)

   ZWn3id = 0
   ZGp3 = 0
   Iret = 0
   ZRet = 0
   icha = 0
   !  AT1 tells whether the cursor has moved from its initial
   !  position in the field.  CLEARD tells if the old string
   !  has been cleared out to make way for the new, something
   !  which should only happen if AT1 is true.
   at1 = .TRUE.
   cleard = .FALSE.

   100 iswi = 0
   mnrow = NMhdrw + CRow
   CALL sccumv(ZCrlin, ZCrcol)
   !  wait for keyboad interrupt
   IF (WInflg == 1) THEN
      !     window command message
      lgrp = 86
   ELSE IF (QFlag == 0) THEN
      !     not all fields protected, 'enter data' message
      lgrp = 85
   ELSE
      !     all fields protected, 'view data' message
      lgrp = 87
   END IF
   CALL zgtkyd(lgrp, CFld, group, code)
   IF (group == 1) THEN
      i = ZHlcol + ZHllen
      IF (ZCrcol > i) THEN
         !        too far in field
         CALL zbeep
      ELSE
         !        save new character
         key = char(code)
         IF (icha == 0) THEN
            !           save current string
            i = ZHlcol + ZHllen - 1
            oldstr = ZMntxt(mnrow)(ZHlcol:i)
            !hnb        CALL ZLJUST (OLDSTR)
            !           first edit, clear whats in field if cursor is
            !           in initial position within field.
            IF (at1) THEN
               ZMntxt(mnrow)(ZHlcol:i) = " "
               cleard = .TRUE.
            END IF
            icha = 1
            ZErr = 0
            at1 = .FALSE.
         END IF
         ZMntxt(mnrow)(ZCrcol - 1:ZCrcol - 1) = key

         IF (FTyp(CFld) == FTi .OR. FTyp(CFld) == FTr .OR. FTyp(CFld) == FTd) THEN
            IF ((key >= "0" .AND. key <= "9") .AND. .NOT.cleard) THEN
               Loop_1_1: DO i = ZCrcol, (ZHlcol + ZHllen - 1)
                  IF (ZMntxt(mnrow)(i:i)/=" ") EXIT Loop_1_1
                  ZMntxt(mnrow)(i:i) = "0"
               END DO Loop_1_1
            END IF
         END IF

         i = SCol(CFld) + FLen(CFld) - 1
         CALL zwrvdr(ZMntxt(mnrow)(ZCrcol - 1:i), ZCrlin, ZCrcol)
         ZMnlen(mnrow) = zlntxt(ZMntxt(mnrow))
         ZCrcol = ZCrcol + 1
      END IF
   ELSE IF (ZRet == 1) THEN
      !     trying to exit, make sure current field value is checked
      iswi = 1
   ELSE IF (WInflg == 1 .AND. group == 2 .AND. (code == 27 .OR. (code == 13 .AND. at1))) THEN
      !     ESCape or <CR> with nothing entered typed in Window mode,
      !     exit Window, remove highlights
      WInflg = 0
      !     Window command again available
      CALL zstcma(9, 1)
      IF (WFld > CFld) THEN
         finc = -1
      ELSE
         finc = 1
      END IF
      IF (WRow > CRow) THEN
         rinc = -1
      ELSE
         rinc = 1
      END IF
      DO tfld = WFld, CFld, finc
         m = SCol(tfld)
         n = SCol(tfld) + FLen(tfld) - 1
         DO trow = WRow, CRow, rinc
            l = NMhdrw + trow - DTrwf + 1
            !               overwrite highlight on screen
            IF (l > NMhdrw .AND. l <= ZB1n) CALL zwrscr(ZMntxt(l)(m:n), l + 1, m + 1)
         END DO
      END DO
      !     restore original highlight
      CFld = WFld
      CRow = WRow
      CALL zlocar(-CFld, Nrow)
   ELSE IF (group == 2 .OR. group == 3) THEN
      !     special character or cursor movement keys
      CALL zcurmv(group, code, ZHlcol, ZHllen, ZCrlin, ZCrcol, iswi, icha, ZMntxt(mnrow), &
            & ZMnlen(mnrow))
      IF ((ZCrcol - 1)/=ZHlcol) at1 = .FALSE.
   END IF

   ji = NMhdrw + CRow
   mi = SCol(CFld)
   ni = SCol(CFld) + FLen(CFld) - 1

   IF (iswi == 1 .AND. ZErr/=2) THEN
      !     switch fields
      ZErr = 0
      at1 = .TRUE.
      cleard = .FALSE.
      IF (icha == 1) THEN
         !        changed current value, check new one(s)
         iwrt = 1
         IF (WInflg == 0) THEN
            !           set window row/field to current row/field
            WFld = CFld
            WRow = CRow
         END IF
         IF (WFld > CFld) THEN
            !           negative increment
            finc = -1
         ELSE
            !           positive increment
            finc = 1
         END IF
         DO tfld = WFld, CFld, finc
            IF (FTyp(tfld) == FTi) THEN
               !              put integer values in reals
               rtmin = IMin(APos(tfld))
               rtmax = IMax(APos(tfld))
            ELSE IF (FTyp(tfld) == FTr) THEN
               !              put integer values in reals
               rtmin = RMin(APos(tfld))
               rtmax = RMax(APos(tfld))
            ELSE IF (FTyp(tfld) == FTd) THEN
               !              put double precision values in reals
               rtmin = REAL(DMin(APos(tfld)), KIND=KIND(rtmin))
               rtmax = REAL(DMax(APos(tfld)), KIND=KIND(rtmax))
            END IF
            IF (WRow > CRow) THEN
               !              negative increment
               rinc = -1
            ELSE
               !              positive increment
               rinc = 1
            END IF
            m = SCol(tfld)
            n = SCol(tfld) + FLen(tfld) - 1
            DO trow = WRow, CRow, rinc
               l = NMhdrw + trow - DTrwf + 1
               IF (FProt(tfld) == 2) THEN
                  !                 protected field in window, overwrite highlight
                  CALL zwrscr(ZMntxt(l)(m:n), l + 1, m + 1)
               ELSE
                  !                 ok to modify this field
                  string = ZMntxt(ji)(mi:ni)
                  k = NMhdrw + trow
                  IF (FTyp(tfld) == FTi .OR. FTyp(tfld) == FTr .OR. FTyp(tfld) == FTd) THEN
                     !                    may have arithmetic expression
                     IF (CRow == trow .AND. CFld == tfld) THEN
                        !                       in the current row and field
                        tmpstr = oldstr
                     ELSE
                        !                       in another part of window
                        tmpstr = ZMntxt(k)(m:n)
                        !hnb                    CALL ZLJUST (TMPSTR)
                     END IF
                     CALL zljust(tmpstr)
                     CALL zljust(string)
                     CALL zarcmp(FTyp(tfld), FLen(tfld), tmpstr, string)
                  END IF
                  IF (FTyp(tfld) == FTf) THEN
                     !                    file type field, check file validity
                     iopen = 0
                     CALL zfilvf(tfld, iopen, string, ZErr)
                  ELSE
                     !                    numeric or character field, verify validity
                     CALL zverif(FTyp(tfld), rtmin, rtmax, FDval(tfld), FDinv(tfld), FLen(tfld), &
                           & iwrt, string, ZErr)
                  END IF
                  !                 ok to rewrite menu text with new value
                  IF (FTyp(tfld) == "C" .OR. FTyp(tfld) == "F") THEN
                     !                    character field, left justify
                     ZMntxt(k)(m:n) = string
                  ELSE
                     !                    numeric field, right justify, clear field first
                     ZMntxt(k)(m:n) = " "
                     IF (zlntxt(string) > 0) THEN
                        !                       something entered in field (otherwise leave field
                        ! blank)
                        j = n - zlntxt(string) + 1
                        ZMntxt(k)(j:n) = string
                     END IF
                  END IF
                  !                   field must be correct and it isn't
                  IF (ZErr/=0 .AND. FProt(tfld) == 1) ZErr = 2
                  IF (ASdsfg(tfld) == "A" .AND. CRow > 1) THEN
                     !                    check to make sure values in ascending order
                     rtmp = chrdec(FLen(tfld), ZMntx1(m, k))
                     rtmp1 = chrdec(FLen(tfld), ZMntx1(m, k - 1))
                     IF (rtmp1 >= rtmp) THEN
                        !                       previous value greater than current, order not
                        ! ascending
                        lgrp = 74
                        wndid = 13
                        CALL zwrtb3(wndid, lgrp)
                     END IF
                  ELSE IF (ASdsfg(tfld) == "D" .AND. CRow > 1) THEN
                     !                    check to make sure values in descending order
                     rtmp = chrdec(FLen(tfld), ZMntx1(m, k))
                     rtmp1 = chrdec(FLen(tfld), ZMntx1(m, k - 1))
                     IF (rtmp1 <= rtmp) THEN
                        !                       previous value less than current, order not
                        ! descending
                        lgrp = 74
                        wndid = 13
                        CALL zwrtb3(wndid, lgrp)
                     END IF
                  END IF
                  !                   rewrite field on screen
                  IF (l > NMhdrw .AND. l <= ZB1n) CALL zwrscr(ZMntxt(k)(m:n), l + 1, m + 1)
               END IF
            END DO
         END DO
         IF (ZErr/=0) THEN
            !           move back to start of this field
            code = -CFld
            !           dont exit
            ZRet = 0
         END IF
         !        turn change flag off
         icha = 0
         IF (WInflg/=0) THEN
            !           turn off windowing, make window command available
            WInflg = 0
            CALL zstcma(9, 1)
         END IF
      END IF
      !           ok current field, locate next field
      IF (ZRet == 0) CALL zlocar(code, Nrow)
   END IF
   !         limits currently displayed, make call to check for matches
   IF (ZWn2id == 8 .AND. ZRet == 0) CALL zlimit
   IF (ZRet/=0) THEN
      !     user wants out

      !PRH  IF (ZRET .EQ. 1 .OR. ZRET .EQ. 2) THEN
      !PRH  shouldn't we only check if user selects next (accept)
      IF (ZRet == 1) THEN
         !        next screen, everything ok here?
         iwrt = 0

         error = .FALSE.
         DO i = 1, NFlds
            k = SCol(i) + FLen(i) - 1
            IF (FTyp(i) == FTi) THEN
               !              put integer values in reals
               rtmin = IMin(APos(i))
               rtmax = IMax(APos(i))
            ELSE IF (FTyp(i) == FTr) THEN
               !              put integer values in reals
               rtmin = RMin(APos(i))
               rtmax = RMax(APos(i))
            ELSE IF (FTyp(i) == FTd) THEN
               !              put double precision values in reals
               rtmin = REAL(DMin(APos(i)), KIND=KIND(rtmin))
               rtmax = REAL(DMax(APos(i)), KIND=KIND(rtmax))
            END IF
            fproti = FProt(i)
            ftypi = FTyp(i)
            fdvali = FDval(i)
            fdinvi = FDinv(i)
            fleni = FLen(i)
            pcol = SCol(i)
            os1 = " "
            os2 = " "
            os3 = " "
            Loop_2_2: DO CRow = 1, Nrow
               rowndx = CRow + NMhdrw
               itmp = index(ZMntxt(rowndx)(pcol:k), cnone)
               ilen = zlntxt(ZMntxt(rowndx)(pcol:k))
               IF (itmp > 0 .OR. ilen == 0) THEN
                  IF (fproti == 1) THEN
                     !                    null value in this field and we wont allow it
                     wndid = 13
                     lgrp = 76
                     CALL zwrtb3(wndid, lgrp)
                     CALL zlocar(-i, CRow)
                     error = .TRUE.
                     erow = CRow
                  END IF
               END IF
               IF (.NOT.error) THEN
                  !                 not a null value, verify its a good one
                  string = ZMntxt(rowndx)(pcol:k)
                  IF (os1/=" ") THEN
                     IF (string == os1) GOTO 102
                     IF (os2/=" ") THEN
                        IF (string == os2) GOTO 102
                        IF (os3/=" ") THEN
                           IF (string == os3) GOTO 102
                           os3 = os2
                           os2 = os1
                           os1 = string
                        ELSE
                           os3 = os2
                           os2 = os1
                           os1 = string
                        END IF
                     ELSE
                        os2 = os1
                        os1 = string
                     END IF
                  ELSE
                     os1 = string
                  END IF
                  IF (ftypi == FTf) THEN
                     !                    file type field, check file validity
                     iopen = 0
                     CALL zfilvf(i, iopen, string, ZErr)
                  ELSE
                     !                    numeric or character field, verify validity
                     CALL zverif(ftypi, rtmin, rtmax, fdvali, fdinvi, fleni, iwrt, string, ZErr)
                  END IF
                  102 IF (ZErr/=0 .AND. (fproti == 1 .OR. FTyp(i) == "F")) THEN
                     !                    field must be correct and it isn't
                     IF (FTyp(i)/="F") THEN
                        !                       display message for numeric/character field
                        wndid = 13
                        lgrp = 75
                        !                       clear out highlight
                        j = ZHlcol + ZHllen - 1
                        CALL zwrscr(ZMntxt(ZHllin + DTrwf - 1)(ZHlcol:j), ZHllin + 1, ZHlcol + 1)
                        !                       now no active highlight
                        ZHllin = 0
                        !                       write error message
                        CALL zwrtb3(wndid, lgrp)
                     END IF
                     !                    move to problem field
                     CALL zlocar(-i, CRow)
                     error = .TRUE.
                     erow = CRow
                  END IF
               END IF
               IF (error) EXIT Loop_2_2
            END DO Loop_2_2
         END DO

         IF (.NOT.error) THEN
            !           all data present
            Iret = 1
            !           may need to open files
            i = 0
            Loop_1_3: DO
               !              check for any file type fields
               i = i + 1
               IF (FTyp(i) == "F") THEN
                  !                 open file by name in this field
                  DO CRow = 1, Nrow
                     !                    open file for each data row
                     rowndx = CRow + NMhdrw
                     k = SCol(i) + FLen(i) - 1
                     string = ZMntxt(rowndx)(SCol(i):k)
                     iopen = 1
                     ZErr = 0
                     CALL zfilvf(i, iopen, string, ZErr)
                     IF (ZErr/=0) THEN
                        !                       couldn't open file
                        ZRet = 0
                        i = NFlds
                     END IF
                  END DO
               END IF
               IF (i >= NFlds) EXIT Loop_1_3
            END DO Loop_1_3
         ELSE
            !           missing data
            ZRet = 0
            CRow = erow
         END IF
      ELSE
         !        other exits
         Iret = ZRet
      END IF
   END IF
   IF (Iret == 0) GOTO 100

   !  set dont save menu
   ZMnsav = 0
   !  reset protection
   i = 0
   CALL zipi(NFlds, i, FProt)

END SUBROUTINE zedit1


SUBROUTINE zlocar(Code, Nrow)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  locate neighbor field according to direction of cursor movement
   !  with arrow keys

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Code
   INTEGER, INTENT(IN) :: Nrow

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CODE   - direction code: =1  up
   !  =2  down
   !  =3  right
   !  =4  left
   !  =7  page up
   !  =8  page down
   !  =9  tab
   !  =13 carriage return
   !  NROW   - number of rows of data

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters
   !  screen control parameters

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   INTEGER, SAVE :: orow

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addhlt, brow, delhlt, i, i2, j, jffld, jinc, jlfld, k, kfrow, kinc, klrow, move, &
         & newlin, ofld, qhlp, rwflg, tcol, trow, wndid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, zlimit, zstcma, zwrhlp, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   move = 0
   brow = DTrwf
   ofld = CFld
   addhlt = 0
   delhlt = 0
   !hnb  IF (CODE.GT.0) OROW= CROW
   orow = CRow

   !  search the closest neighbor
   IF (Code == 1) THEN
      !     up one line
      IF (CRow > 1) THEN
         !        ok to move up
         newlin = ZHllin - 1
         IF (newlin <= NMhdrw) THEN
            !           at top of current window, need to move up menu text
            DTrwf = DTrwf - 1
            newlin = NMhdrw + 1
         END IF
         CRow = CRow - 1
      ELSE
         !        already at the top
         newlin = ZHllin
      END IF
   ELSE IF (Code == 2) THEN
      !     down one line
      IF (CRow < Nrow) THEN
         !        ok to move down
         newlin = ZHllin + 1
         IF (newlin > ZB1n) THEN
            !           need to move down menu text
            DTrwf = DTrwf + 1
            newlin = ZHllin
         END IF
         CRow = CRow + 1
      ELSE
         !        already at bottom
         newlin = ZHllin
      END IF
   ELSE IF (Code == 3) THEN
      !     move right
      IF (NFlds > 1) THEN
         !        other fields to move to
         IF (CFld < NFlds .OR. WInflg == 0) THEN
            !           ok to move right
            !           10         CONTINUE
            !           look for unprotected field
            IF (CFld < NFlds) THEN
               !              move right one field
               CFld = CFld + 1
            ELSE IF (WInflg == 0) THEN
               !              move to leftmost field
               CFld = 1
            ELSE
               !              cant move right, its protected
               CFld = ofld
            END IF
            !           IF (FPROT(CFLD).EQ.2) GO TO 10
            !             changed fields
            IF (CFld/=ofld) move = 1
         END IF
      END IF
      newlin = ZHllin
   ELSE IF (Code == 4) THEN
      !     move left
      IF (NFlds > 1) THEN
         !        other fields to move to
         IF (CFld > 1 .OR. WInflg == 0) THEN
            !           ok to move left
            !           20         CONTINUE
            IF (CFld > 1) THEN
               !              move left one field
               CFld = CFld - 1
            ELSE IF (WInflg == 0) THEN
               !              move to rightmost field
               CFld = NFlds
            ELSE
               !              cant move left, its protected
               CFld = ofld
            END IF
            !           IF (FPROT(CFLD).EQ.2) GO TO 20
            !             changed fields
            IF (CFld/=ofld) move = 1
         END IF
      END IF
      newlin = ZHllin
   ELSE IF (Code == 7) THEN
      !     page up
      IF (DTrwf > 1) THEN
         !        room to move up
         trow = ZB1n - NMhdrw
         !           cant move up that much
         IF (trow >= DTrwf) trow = DTrwf - 1
         DTrwf = DTrwf - trow
         CRow = CRow - trow
         newlin = ZHllin
      ELSE
         !        move to top of current screen
         newlin = NMhdrw + 1
         CRow = 1
      END IF
   ELSE IF (Code == 8) THEN
      !     page down
      trow = DTrwf + ZB1n - NMhdrw
      IF (trow <= Nrow) THEN
         !        room to move down
         !           cant move that far
         IF (trow + ZB1n - NMhdrw > Nrow) trow = Nrow - ZB1n + NMhdrw + 1
         DTrwf = trow
         CRow = CRow + DTrwf - brow
         newlin = ZHllin
      ELSE
         !        bottom row is on current screen
         newlin = NMhdrw + Nrow - DTrwf + 1
         CRow = Nrow
      END IF
   ELSE IF ((Code == 13 .OR. Code == 9) .AND. WInflg == 0) THEN
      Loop_1_1: DO
         !        carriage return or tab (not allowed when windowing)
         !        look for unprotected field
         CFld = CFld + 1
         IF (CFld > NFlds) THEN
            !           move to first field, next line if possible
            CFld = 1
            IF (CRow < Nrow) THEN
               !              can still move down a row
               CRow = CRow + 1
               !               at bottom of page
               IF (ZHllin >= ZB1n) DTrwf = DTrwf + 1
            END IF
         END IF
         IF (FProt(CFld)/=2 .OR. QFlag/=0) THEN
            !         changed fields
            IF (CFld/=ofld) move = 1
            IF (CRow/=orow .AND. DTrwf == brow) THEN
               !              changed highlight rows
               newlin = ZHllin + 1
            ELSE
               !              same row
               newlin = ZHllin
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE IF (Code < 0) THEN
      !     move to this absolute field
      CFld = -Code
      !hnb  begin
      DTrwl = DTrwf + ZB1n - NMhdrw - 1
      !hnb  end
      IF (CRow < DTrwf) THEN
         !        moving to a row above top of window
         DTrwf = CRow
      ELSE IF (CRow > DTrwl) THEN
         !        moving to a row below bottom of window
         !hnb     begin
         DTrwf = CRow - ZB1n + NMhdrw + 1
         IF (DTrwf < 1) DTrwf = DTrwf + (1 - DTrwf)
         !hnb     end
      END IF
      newlin = NMhdrw + CRow - DTrwf + 1
   END IF
   !  calc last data row
   DTrwl = DTrwf + ZB1n - NMhdrw - 1

   IF (DTrwf/=brow .OR. Code == 7 .OR. Code == 8) THEN
      IF (DTrwf/=brow .OR. WInflg == 1) THEN
         !        rewrite screen and remove all highlights
         j = NMhdrw + 1
         DO i = DTrwf, DTrwl
            !           write this line
            j = j + 1
            CALL zwrscr(ZMntxt(NMhdrw + i), j, i2)
         END DO
      END IF
      rwflg = 1
   ELSE
      !     no screen rewrite needed
      rwflg = 0
   END IF

   IF (WInflg/=1) THEN
      !     move field
      delhlt = 3
      addhlt = 3
      !     windowing on, see if window size changes
   ELSE IF (abs(CRow - WRow) > abs(orow - WRow)) THEN
      !     moving away from start, add highlight
      addhlt = 1
   ELSE IF (abs(CRow - WRow) < abs(orow - WRow)) THEN
      !     moving toward start, remove highlight
      delhlt = 1
   ELSE IF (abs(CFld - WFld) > abs(ofld - WFld)) THEN
      !     moving away from start, add highlight
      addhlt = 2
   ELSE IF (abs(CFld - WFld) < abs(ofld - WFld)) THEN
      !     moving toward from start, remove highlight
      delhlt = 2
   END IF

   IF (delhlt/=0 .AND. DTrwf == brow) THEN
      !     remove highlighted fields
      IF (delhlt == 1) THEN
         !        remove a row
         jffld = WFld
         jlfld = ofld
         IF (WFld > ofld) THEN
            !           move left
            jinc = -1
         ELSE
            !           move right
            jinc = 1
         END IF
         kfrow = orow
         klrow = orow
         kinc = 1
      ELSE IF (delhlt == 2) THEN
         !        remove a field
         jffld = ofld
         jlfld = ofld
         jinc = 1
         kinc = 1
         IF (WRow > orow) THEN
            !           move up
            kfrow = orow
            klrow = WRow
            !             only rows on screen
            IF (klrow > DTrwl) klrow = DTrwl
         ELSE
            !           move down
            kfrow = WRow
            !             only rows on screen
            IF (WRow < DTrwf) kfrow = DTrwf
            klrow = orow
         END IF
      ELSE
         !        no window
         jffld = ofld
         jlfld = ofld
         jinc = 1
         kfrow = orow
         klrow = orow
         kinc = 1
      END IF
      DO j = jffld, jlfld, jinc
         !        fields
         tcol = SCol(j)
         DO k = kfrow, klrow, kinc
            !           rows
            i = tcol + FLen(j) - 1
            trow = k - DTrwf + NMhdrw
            CALL zwrscr(ZMntxt(k + NMhdrw)(tcol:i), trow + 2, tcol + 1)
         END DO
      END DO
   END IF
   !       highlight whats left
   IF (rwflg == 1 .AND. delhlt == 1) addhlt = 1
   IF (addhlt/=0) THEN
      !     highlight fields
      IF (addhlt == 1) THEN
         !        add a row
         jffld = WFld
         jlfld = CFld
         IF (WFld > CFld) THEN
            !           move left
            jinc = -1
         ELSE
            !           move right
            jinc = 1
         END IF
         IF (rwflg/=1) THEN
            !           just the current row
            kfrow = CRow
            klrow = CRow
            !           rewrite on, lots to highlight
         ELSE IF (Code == 1 .OR. Code == 7) THEN
            !           up
            IF (WRow > DTrwl) THEN
               !              just to bottom of screen
               klrow = DTrwl
            ELSE IF (WRow < DTrwf) THEN
               !              window starts above screen, highlight top row
               klrow = DTrwf
            ELSE
               !              to bottom of window
               klrow = WRow
            END IF
            kfrow = CRow
         ELSE IF (Code == 2 .OR. Code == 8) THEN
            !           down
            IF (WRow < DTrwf) THEN
               !              from start of screen
               kfrow = DTrwf
            ELSE
               !              from start of window
               kfrow = WRow
            END IF
            klrow = CRow
         END IF
         IF (kfrow > klrow) THEN
            !           starting below final row
            kinc = -1
         ELSE
            kinc = 1
         END IF
      ELSE IF (addhlt == 2) THEN
         !        add a field
         jffld = CFld
         jlfld = CFld
         jinc = 1
         kinc = 1
         IF (WRow > CRow) THEN
            !           move up
            kfrow = CRow
            klrow = WRow
            !             only rows on screen
            IF (klrow > DTrwl) klrow = DTrwl
         ELSE
            !           move down
            kfrow = WRow
            !             only rows on screen
            IF (WRow < DTrwf) kfrow = DTrwf
            klrow = CRow
         END IF
      ELSE
         !        no window
         jffld = CFld
         jlfld = CFld
         jinc = 1
         kfrow = CRow
         klrow = CRow
         kinc = 1
      END IF
      DO j = jffld, jlfld, jinc
         !        fields
         tcol = SCol(j)
         DO k = kfrow, klrow, kinc
            !           rows
            i = tcol + FLen(j) - 1
            trow = k - DTrwf + NMhdrw
            CALL zwrvdr(ZMntxt(k + NMhdrw)(tcol:i), trow + 2, tcol + 1)
         END DO
      END DO
   END IF
   !  reset highlighted cursor
   ZHllin = newlin
   ZHlcol = SCol(CFld)
   ZHllen = FLen(CFld)
   !  move cursor
   ZCrlin = ZHllin + 1
   ZCrcol = ZHlcol + 1
   CALL sccumv(ZCrlin, ZCrcol)

   IF (move == 1) THEN
      !     changed fields, display new limits or help?
      IF (ZWn2id == 8) THEN
         !        yes, show new field's limits
         CALL zlimit
      ELSE IF (ZWn2id == 7) THEN
         !        show new help
         qhlp = 1
         wndid = 7
         CALL zwrhlp(ZMesfl, GPtr, HPtr(CFld), wndid, qhlp)
      END IF
   END IF

   !  up page/down page available?
   IF (CRow > 1 .AND. ZCmdav(15) == 0) THEN
      !     make up page available
      CALL zstcma(15, 1)
   ELSE IF (CRow == 1 .AND. ZCmdav(15) == 1) THEN
      !     make up page unavailable
      CALL zstcma(15, 0)
   END IF
   IF (CRow < Nrow .AND. ZCmdav(14) == 0) THEN
      !     make down page available
      CALL zstcma(14, 1)
   ELSE IF (CRow == Nrow .AND. ZCmdav(14) == 1) THEN
      !     make down page unavailable
      CALL zstcma(14, 0)
   END IF

END SUBROUTINE zlocar


SUBROUTINE zwrmn1
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  rewrite 2-d data screen

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, j, lrow, nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   !  EXTERNAL   ZWRVDR

   EXTERNAL zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2

   !  always write header
   DO i = 1, NMhdrw
      CALL zwrscr(ZMntxt(i), i + 1, i2)
   END DO

   IF (ZHllin > ZB1n) THEN
      !     highlighted field outside of new window
      DTrwf = DTrwf + ZHllin - ZB1n
      ZHllin = ZB1n
      ZCrlin = ZHllin + 1
   END IF
   !  new last row
   DTrwl = DTrwf + ZB1n - NMhdrw - 1
   nrow = ZMnnli - NMhdrw
   IF (DTrwl > nrow) THEN
      !     move up
      DTrwl = nrow
      j = DTrwf
      DTrwf = DTrwl - ZB1n + NMhdrw + 1
      !         display starts at first data row
      IF (DTrwf < 1) DTrwf = 1
      ZHllin = ZHllin + j - DTrwf
      ZCrlin = ZHllin + 1
   END IF
   !  rewrite screen
   j = NMhdrw + 1
   IF (NMhdrw + DTrwl < ZB1n) THEN
      !     need some blank menu text to fill screen
      lrow = ZB1n - NMhdrw
   ELSE
      !     data fills up screen
      lrow = DTrwl
   END IF
   DO i = DTrwf, lrow
      !     write this line
      j = j + 1
      CALL zwrscr(ZMntxt(NMhdrw + i), j, i2)
   END DO

END SUBROUTINE zwrmn1


SUBROUTINE q2init(Messfl, Sclu, Sgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set values in common for a 2-dimensional data screen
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

END SUBROUTINE q2init


SUBROUTINE q2edit(Nrow, Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Edit screen of 2-dimensional data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(INOUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NROW   - number of rows of data values
   !  IRET   - value of user exit command

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zedit1

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  perform data screen editing
   CALL zedit1(Nrow, Iret)

END SUBROUTINE q2edit
