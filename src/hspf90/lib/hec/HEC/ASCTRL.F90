SUBROUTINE asctrl(Iunit, Cfun, Iarg1, Iarg2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   CHARACTER(*), INTENT(IN) :: Cfun
   INTEGER, INTENT(INOUT) :: Iarg1
   INTEGER, INTENT(INOUT) :: Iarg2
   !
   ! Local variable declarations
   !
   CHARACTER(2), DIMENSION(19), SAVE :: cact
   CHARACTER(3), DIMENSION(19), SAVE :: cseq
   CHARACTER(9) :: cstr, cterm
   INTEGER :: i, iact, j, nchr
   EXTERNAL chrlnb, chrwt, remblk
   !
   ! End of declarations
   !

   !     ANSI Screen Control - Erases screen, moves cursor,
   !     changes attributes, etc. for terminals meeting ANSI standards.

   !     Move Cursor
   DATA cact(1)/"MC"/, cseq(1)/"[X "/
   !     Delete Character(s)
   DATA cact(2)/"DC"/, cseq(2)/"[P "/
   !     Cursor Right
   DATA cact(3)/"CR"/, cseq(3)/"[C "/
   !     Cursor Left
   DATA cact(4)/"CL"/, cseq(4)/"[D "/
   !     Cursor Up
   DATA cact(5)/"CU"/, cseq(5)/"[A "/
   !     Cursor Down
   DATA cact(6)/"CD"/, cseq(6)/"[B "/
   !     Delete Line(s)
   DATA cact(7)/"DL"/, cseq(7)/"[M "/
   !     Insert Line(s)
   DATA cact(8)/"IL"/, cseq(8)/"[L "/
   !     Insert Character Mode
   DATA cact(9)/"IC"/, cseq(9)/"[4h"/
   !     Type Over Mode
   DATA cact(10)/"TO"/, cseq(10)/"[4l"/
   !     Clear Screen
   DATA cact(11)/"CS"/, cseq(11)/"[2J"/
   !     Erase Line
   DATA cact(12)/"EL"/, cseq(12)/"[2K"/
   !     Keypad Application Mode
   DATA cact(13)/"KA"/, cseq(13)/"=  "/
   !     Keypad Numeric Mode
   DATA cact(14)/"KN"/, cseq(14)/">  "/
   !     Bold
   DATA cact(15)/"BO"/, cseq(15)/"[1m"/
   !     Blinking
   DATA cact(16)/"BL"/, cseq(16)/"[5m"/
   !     Underline
   DATA cact(17)/"UL"/, cseq(17)/"[4m"/
   !     Reverse Video
   DATA cact(18)/"RV"/, cseq(18)/"[7m"/
   !     Normal Attributes
   DATA cact(19)/"NO"/, cseq(19)/"[0m"/

   !     Is the command function long enough?
   j = len(Cfun)
   IF (j < 2) RETURN

   !     Determine which function this is
   DO i = 1, 19
      IF (Cfun == cact(i)) THEN
         iact = i
         GOTO 100
      END IF
   END DO
   !     Function not recognized - return
   RETURN

   !     Is this the cursor move function? (special function)
   100 IF (iact == 1) THEN
      WRITE(cstr, 99001) Iarg1, Iarg2
      99001 FORMAT("[", i3, ";", i3, "H")
      GOTO 200

      !     Does this function use an argument?
   ELSE IF (iact <= 8) THEN
      IF (Iarg1 > 1) THEN
         cstr = cseq(iact)(1:1) // "   " // cseq(iact)(2:2)
         WRITE(cstr(2:4), "(I3)") Iarg1
         GOTO 200
      END IF
   END IF

   !     No Arguments - send out sequence
   CALL chrlnb(cseq(iact), nchr)
   CALL chrwt(Iunit, char(27) // cseq(iact), nchr + 1)
   RETURN

   !     Arguements used - remove blanks then send out sequence
   200 CALL remblk(cstr, cterm, nchr)
   CALL chrwt(Iunit, char(27) // cterm, nchr + 1)

END SUBROUTINE asctrl
