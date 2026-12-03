!     z4util.f 2.1 9/4/91

SUBROUTINE zslmnn(Numb, Width, Clen, Ans, Id, Iret)
   USE hspf_response_state, ONLY: &
         nans, &
         lans, &
         dans, &
         quinit, &
         rsinit, &
         zoplin, &
         zopcol, &
         zoplen, &
         tans, &
         uans
   USE hspf_zcntrl_state, ONLY: &
         zerr, &
         zret, &
         zmesfl, &
         zdtyp, &
         zclen, &
         zcwid, &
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
         gptr, &
         hptr, &
         hpinit, &
         zmntxt, &
         zb1f, &
         zb1n
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  To perform menu selection for given template file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Numb
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(INOUT) :: Ans
   CHARACTER(*), INTENT(OUT) :: Id
   INTEGER, INTENT(INOUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NUMB   - number option flag (0- no numbers, 1- number options)
   !  WIDTH  - column width
   !  CLEN   - column length
   !  ANS    - users answer
   !  ID     - return ID
   !  IRET   - return control code
   !  1 - next screen
   !  2 - prev screen

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ccol, clin, code, group, i, i1, ign, ilen, inum, iwrt, j, k, l, lcol, lrow, m, max, &
         min, minh, minv, mxcol, oans, prmind, prmval, qhlp, tmpans, ulen, wndid, zconct, &
         zresp, ztest
   INTEGER, DIMENSION(64) :: zconfl

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, qupcas, sccumv, z4pos, zdrwsc, zgtkey, zgtkyd, zipi, zmvmse, zstcma, zwrhlp, &
         zwrscr, zwrtb3, zwrtmn, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ztest = 0
   i1 = 1
   mxcol = 1 + (NAns - 1) / Clen

   !  write screen
   ZDtyp = 2
   tmpans = DAns
   !       temporarily set DANS (in common) to current option
   !       so that proper help info is displayed in ZDRWSC
   IF (Ans > 0) DAns = Ans
   CALL zdrwsc
   !  reset DANS
   DAns = tmpans
   !  allowable numeric responses are ascii codes for numbers
   min = 49
   max = min + NAns - 1
   !       more than 9 responses allowed
   IF (max > 57) max = 57

   !  display menu
   IF (Ans == 0) THEN
      !     need a value for ANS
      IF (DAns > 0) THEN
         !        use default
         Ans = DAns
      ELSE
         !        default to first
         Ans = 1
      END IF
   END IF
   !  set highlight for default
   CALL z4pos(ZClen, ZCwid, ZOplin(Ans), ZOpcol(Ans), ZOplen(Ans), ZHllin, ZHlcol, ZHllen)
   CALL zwrtmn(ZB1f, ZB1n, i1, ZMntxt, ZMnlen)

   !  position cursor in lower right corner
   ZCrlin = 23
   ZCrcol = 79
   ZWn3id = 0
   ZGp3 = 0
   ZRet = 0
   Iret = 0
   100 iwrt = 0
   !  wait for keyboad interrupt
   CALL sccumv(ZCrlin, ZCrcol)
   ign = 41
   CALL zgtkyd(ign, Ans, group, code)
   IF (group == 7) THEN
      lrow = code / 1000
      lcol = mod(code, 1000)
      CALL zmvmse(lrow, lcol, oans)
      WRITE(99, *) "ZSLMNN:", Ans, oans, lrow, lcol, ZRet
      IF (oans > 0) THEN
         !        use clicked on a menu option
         IF (Ans == oans) THEN
            !           click on this field - choose it
            ZRet = 1
            Iret = ZRet
         ELSE
            Ans = oans
            iwrt = 1
         END IF
      END IF
   END IF
   IF (ZRet == 0 .OR. Ans == 0) THEN
      !     no selection yet
      ZErr = 0
      IF (group == 3) THEN
         !        not a number
         inum = 0
         IF (code == 1) THEN
            !           up arrow
            iwrt = 1
            minv = 1000
            j = Ans
            DO i = 1, NAns
               IF (i/=Ans) THEN
                  !                 check each field except current one
                  IF (ZOplin(i) < ZOplin(Ans)) THEN
                     !                    go up
                     l = ZOplin(Ans) - ZOplin(i)
                  ELSE
                     !                    go to bottom
                     l = ZOplin(Ans) - ZOplin(i) + 14
                  END IF
                  IF (l < minv) THEN
                     !                    new closest
                     j = i
                     minv = l
                     minh = iabs(ZOpcol(Ans) - ZOpcol(i))
                  ELSE IF (l == minv) THEN
                     !                    might be close, check column
                     m = iabs(ZOpcol(Ans) - ZOpcol(i))
                     IF (m < minh) THEN
                        !                       new closest
                        j = i
                        minv = l
                        minh = iabs(ZOpcol(Ans) - ZOpcol(i))
                     END IF
                  END IF
               END IF
            END DO
            !               change to new menu option
            IF (j/=Ans) Ans = j
         ELSE IF (code == 2) THEN
            !           down arrow
            iwrt = 1
            minv = 1000
            j = Ans
            DO i = 1, NAns
               IF (i/=Ans) THEN
                  !                 check each field except current one
                  IF (ZOplin(i) > ZOplin(Ans)) THEN
                     !                    go down
                     l = ZOplin(i) - ZOplin(Ans)
                  ELSE
                     !                    go to top
                     l = ZOplin(i) - ZOplin(Ans) + 14
                  END IF
                  IF (l < minv) THEN
                     !                    new closest
                     j = i
                     minv = l
                     minh = iabs(ZOpcol(Ans) - ZOpcol(i))
                  ELSE IF (l == minv) THEN
                     !                    might be close, check columns
                     m = iabs(ZOpcol(Ans) - ZOpcol(i))
                     IF (m < minh) THEN
                        !                       new closest
                        j = i
                        minv = l
                        minh = iabs(ZOpcol(Ans) - ZOpcol(i))
                     END IF
                  END IF
               END IF
            END DO
            !               change to new menu option
            IF (j/=Ans) Ans = j
         ELSE IF (code == 3) THEN
            !           right arrow
            iwrt = 1
            minh = 1000
            j = Ans
            DO i = 1, NAns
               !              check each field
               IF (i/=Ans) THEN
                  !                 dont check current field
                  IF (ZOplin(i) == ZOplin(Ans)) THEN
                     !                    same menu record
                     IF (ZOpcol(i) >= ZOpcol(Ans)) THEN
                        !                       new is to right
                        l = ZOpcol(i) - ZOpcol(Ans)
                     ELSE
                        !                       new is to left
                        l = ZOpcol(i) - ZOpcol(Ans) + 78
                     END IF
                     IF (l < minh) THEN
                        !                       new closest
                        minh = l
                        j = i
                     END IF
                  END IF
               END IF
            END DO
            !               change to new menu option
            IF (j/=Ans) Ans = j
         ELSE IF (code == 4) THEN
            !           left arrow
            iwrt = 1
            minh = 1000
            j = Ans
            DO i = 1, NAns
               !              check each option
               IF (i/=Ans) THEN
                  !                 dont check current field
                  IF (ZOplin(i) == ZOplin(Ans)) THEN
                     !                    same menu record
                     IF (ZOpcol(i) <= ZOpcol(Ans)) THEN
                        !                       new is to left
                        l = ZOpcol(Ans) - ZOpcol(i)
                     ELSE
                        !                       new is to right
                        l = ZOpcol(Ans) - ZOpcol(i) + 78
                     END IF
                     IF (l < minh) THEN
                        !                       new closest
                        minh = l
                        j = i
                     END IF
                  END IF
               END IF
            END DO
            !               change to new menu option
            IF (j/=Ans) Ans = j
         END IF
      ELSE IF (group == 1) THEN
         !        normal ASCII
         IF (((code >= min .AND. code <= max) .OR. (code == 48 .AND. inum/=0)) .AND. Numb == 1) THEN
            !           a number, and were accepting numbers
            IF (inum/=0 .AND. NAns > 9) THEN
               !              might be second digit
               j = Ans * 10 + code - min + 1
               IF (j <= NAns) THEN
                  !                 good value
                  Ans = j
                  iwrt = 1
               END IF
               inum = 0
            END IF
            IF (iwrt == 0 .AND. Ans/=code - min + 1) THEN
               !              move directly to option specified
               Ans = code - min + 1
               iwrt = 1
               inum = Ans
            END IF
         ELSE
            !           not a number
            inum = 0
            !           maybe user specified character string
            ulen = 1
            UAns(ulen) = char(code)
            !           be sure upper case
            CALL qupcas(i1, UAns(ulen))
            !               get rid of old option
            IF (ZHllen > 0) CALL zwrscr(ZMntxt(ZHllin)(ZHlcol:ZHlcol + ZHllen - 1), ZHllin + 1, &
                  ZHlcol + 1)
            !           no conflicts yet
            zconct = 0
            CALL zipi(NAns, zconct, zconfl)
            Loop_1_1: DO
               !              check answer
               zconct = 0
               j = ulen
               DO i = 1, NAns
                  IF (zconfl(i) == ulen - 1) THEN
                     !                    a match last time
                     IF (UAns(ulen) == TAns(j)) THEN
                        !                       a match this time
                        zconct = zconct + 1
                        zconfl(i) = ulen
                        zresp = i
                        CALL z4pos(ZClen, ZCwid, ZOplin(i), ZOpcol(i), ZOplen(i), clin, ccol, k)
                        CALL zwrvdr(ZMntxt(clin)(ccol + Numb:ccol + Numb + ulen - 1), clin + 1, &
                              ccol + Numb + 1)
                     ELSE IF (ulen > 1) THEN
                        !                       get rid of old inverse video
                        CALL z4pos(ZClen, ZCwid, ZOplin(i), ZOpcol(i), ZOplen(i), clin, ccol, k)
                        CALL zwrscr(ZMntxt(clin)(ccol + Numb:ccol + Numb + ulen - 1), clin + 1, &
                              ccol + Numb + 1)
                     END IF
                  END IF
                  j = j + LAns
               END DO
               IF (zconct > 1 .AND. ulen < LAns) THEN
                  !                 conflicts, get another character
                  CALL sccumv(ZCrlin, ZCrcol)
                  ign = 42
                  wndid = 12
                  CALL zwrtb3(wndid, ign)
                  CALL zgtkey(group, code)
                  ulen = ulen + 1
                  UAns(ulen) = char(code)
                  !                 convert to upper case
                  CALL qupcas(i1, UAns(ulen))
               ELSE IF (zconct == 1) THEN
                  !                 good answer
                  Ans = zresp
                  iwrt = 1
                  ulen = LAns + 1
                  !                 jlk 9/2 quick exit without confirmation
                  ZRet = 1
                  Iret = ZRet
               ELSE
                  !                 bad answer
                  ulen = LAns + 1
                  ign = 43
                  wndid = 13
                  CALL zwrtb3(wndid, ign)
                  !                   write old option in inverse video
                  IF (ZHllen > 0) CALL zwrvdr(ZMntxt(ZHllin)(ZHlcol:ZHlcol + ZHllen - 1), ZHllin + &
                        1, &
                        ZHlcol + 1)
               END IF
               IF (ulen > LAns) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
      ELSE IF (group == 2 .AND. code == 9) THEN
         !        tab
         IF (Ans == NAns) THEN
            !           at bottom, go to top
            Ans = 1
         ELSE
            Ans = Ans + 1
         END IF
         iwrt = 1
      ELSE IF (group == 2 .AND. code == 13) THEN
         !        carriage return, may need to do something
         prmind = 9
         CALL anprgt(prmind, prmval)
         IF (prmval == 2) THEN
            !           treat CR down arrow
            IF (Ans == NAns) THEN
               !              at bottom, go to top
               Ans = 1
            ELSE
               Ans = Ans + 1
            END IF
            iwrt = 1
         ELSE IF (prmval == 3) THEN
            !           treat CR as 'next' command
            ZRet = 1
            Iret = ZRet
         END IF
      ELSE
         !        not a number
         inum = 0
      END IF
   ELSE
      !     an option has been selected
      Iret = ZRet
   END IF

   IF (Iret == 0) THEN
      IF (iwrt == 1) THEN
         !        rewrite menu with different option in reverse video
         !             turn off inverse video on old option
         IF (ZHllen > 0) CALL zwrscr(ZMntxt(ZHllin)(ZHlcol:ZHlcol + ZHllen - 1), ZHllin + 1, ZHlcol&
               + 1)
         !        set new option
         CALL z4pos(ZClen, ZCwid, ZOplin(Ans), ZOpcol(Ans), ZOplen(Ans), ZHllin, ZHlcol, ZHllen)
         !        write new option in inverse video
         CALL zwrvdr(ZMntxt(ZHllin)(ZHlcol:ZHlcol + ZHllen - 1), ZHllin + 1, ZHlcol + 1)
         IF (ZWn2id == 7) THEN
            !           show new help
            qhlp = 1
            wndid = 7
            CALL zwrhlp(ZMesfl, GPtr, HPtr(Ans), wndid, qhlp)
         END IF
      END IF
   END IF
   IF (Iret == 0) GOTO 100

   IF (Iret == 1) THEN
      !     make sure new position is set on new option
      CALL z4pos(ZClen, ZCwid, ZOplin(Ans), ZOpcol(Ans), ZOplen(Ans), ZHllin, ZHlcol, ZHllen)
      !     pass users choice back to calling program
      ilen = lenstr(LAns, TAns((Ans - 1) * LAns + 1))
      !     use only the length of the current menu option
      ztest = ZHlcol + ilen - 1
      IF (ztest <= 78) THEN
         Id = ZMntxt(ZHllin)(ZHlcol:ZHlcol + ilen - 1)
      ELSE
         Id = ZMntxt(ZHllin)(ZHlcol:78)
      END IF
   END IF
   !  turn off inverse video
   !  CALL ZWRSCR (ZMNTXT(ZHLLIN)(ZHLCOL:ZHLCOL+ZHLLEN-1),
   !  1             ZHLLIN+1,ZHLCOL+1)
   !  move cursor to bottom of screen
   CALL sccumv(24, 80)
   !  no active highlight
   ZHllin = 0
   !  set dont save menu
   ZMnsav = 0
   !  turn off some commands
   DO i = 17, 18
      CALL zstcma(i, 0)
   END DO
   !  reset question, response, and help init flags
   QUinit = 0
   RSinit = 0
   HPinit = 0

END SUBROUTINE zslmnn


SUBROUTINE z4pos(Zclen, Zcwid, Oplin, Opcol, Oplen, Zhllin, Zhlcol, Zhllen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Zclen
   INTEGER, INTENT(IN) :: Zcwid
   INTEGER, INTENT(IN) :: Oplin
   INTEGER, INTENT(IN) :: Opcol
   INTEGER, INTENT(IN) :: Oplen
   INTEGER, INTENT(OUT) :: Zhllin
   INTEGER, INTENT(OUT) :: Zhlcol
   INTEGER, INTENT(OUT) :: Zhllen
   !
   ! End of declarations
   !

   !  Calculate line, column, and position to highlight
   !  for current menu option.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINTIONS + + +
   !  ZCLEN  - number of lines offset to center
   !  ZCWID  - number of characters offset to center
   !  OPLIN  - line number in screen buffer containing option
   !  OPCOL  - column number in screen buffer containing option
   !  OPLEN  - length of option and description in text buffer
   !  ZHLLIN - line number on screen containing option
   !  ZHLCOL - column number on screen where option starts
   !  ZHLLEN - length of option and description on screen to highlight

   !  + + + END SPECIFICATIONS + + +

   Zhllin = Oplin + Zclen
   Zhlcol = Opcol + Zcwid
   Zhllen = Oplen

END SUBROUTINE z4pos
