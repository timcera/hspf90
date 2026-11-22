SUBROUTINE prtcr1(Ix, Iy, Ctabin, Istat)
   IMPLICIT NONE
   INCLUDE 'PNUMS.H'
   INCLUDE 'PTAB.H'
   INCLUDE 'PCCDEF.H'
   !
   ! COMMON variable declarations
   !
   LOGICAL :: LTabex
   COMMON /tabexi/ LTabex
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ix
   INTEGER, INTENT(OUT) :: Iy
   CHARACTER(*), INTENT(IN) :: Ctabin
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, k
   EXTERNAL hec_abort
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PRTCR1' RETURNS THE XY COORDINATES OF
   !        THE AREA ON THE BIT PAD SPECIFIED BY THE USER.  THE
   !        SUBROUTINE IS USED ONLY WHEN THE CHARACTER STRING
   !        CONTAINING THE TABLET'S RESPONSE IS ALREADY KNOWN.
   !        IF THE RESPONSE IS NOT KNOWN, THE SUBROUTINE
   !        'PRTCRX' SHOULD BE CALLED.  'PRTCR1' WAS DEVELOPED
   !        IN ORDER TO ALLOW 'PANRED' TO DETERMINE THE TYPE
   !        OF TABLET BEING USED, AND SIMPLY READ FROM THE
   !        TABLET OR THE KEYBOARD, DEPENDING ON WHICH IS USED.

   !ADD C.PNUMS
   !ADD C.PTAB
   !ADD C.PCCDEF

   Istat = 0
   !   ***
   !   ***
   !   ** IF THE TABLET IS A TEK 4014 THE CONTROL IS SENT HERE
   !   ***
   IF (LTktab) THEN
      Ix = 0
      Iy = 0
      IF ((Ctabin(1:1) == "J") .OR. (Ctabin(1:1) == "M")) THEN
         Ix = ((ichar(Ctabin(5:5)) - 32) * 128 + (ichar(Ctabin(6:6)) - 32) * 4 &
               + mod(ichar(Ctabin(3:3)), 4))
         Iy = ((ichar(Ctabin(2:2)) - 32) * 128 + (ichar(Ctabin(4:4)) - 32) * 4 &
               + mod((ichar(Ctabin(3:3)) / 4), 4)&
               & )
         RETURN
      ELSE
         DO k = 1, 6
            IF (ichar(Ctabin(k:k))/=19) GOTO 20
         END DO
         CALL hec_abort
         20 Istat = -1
         RETURN
      END IF
   ELSE
      !   ***
      !   ***
      !   ** DECODE COORDINATES BASED ON TABLET TYPE AND FORMAT
      !   ***
      !   ***
      !   ** IF THE TABLET IS A SUMMAGRAPHICS, 13 CHAR FORMAT
      !   ** CONTROL OF THE SUBROUTINE GOES HERE
      !   ***
      IF (ITblty == 2) THEN
         IF (ichar(Ctabin(5:5))/=44) GOTO 50
         IF (ichar(Ctabin(10:10))/=44) GOTO 50
         DO i = 1, 4
            IF (ichar(Ctabin(i:i)) > 57) GOTO 50
            IF (ichar(Ctabin(i:i)) < 48) GOTO 50
         END DO
         DO i = 6, 9
            IF (ichar(Ctabin(i:i)) > 57) GOTO 50
            IF (ichar(Ctabin(i:i)) < 48) GOTO 50
         END DO
         Ix = ((ichar(Ctabin(1:1)) - 48) * 1000 + (ichar(Ctabin(2:2)) - 48) * 100 &
               + (ichar(Ctabin(3:3)) - 48) &
               & * 10 &
               + (ichar(Ctabin(4:4)) - 48))
         Iy = ((ichar(Ctabin(6:6)) - 48) * 1000 + (ichar(Ctabin(7:7)) - 48) * 100 &
               + (ichar(Ctabin(8:8)) - 48) &
               & * 10 &
               + (ichar(Ctabin(9:9)) - 48))

         !   ***
         !   ***
         !   ** IF THE TABLET IS A TEK, 18 CHARACTER FORMAT
         !   ** CONTROL OF THE SUBROUTINE GOES HERE
         !   ***
      ELSE IF (ITblty == 3) THEN
         IF (ichar(Ctabin(6:6))/=44) GOTO 50
         IF (ichar(Ctabin(12:12))/=44) GOTO 50
         IF (ichar(Ctabin(15:15))/=44) GOTO 50
         DO i = 2, 5
            IF (ichar(Ctabin(i:i)) > 57) GOTO 50
            IF (ichar(Ctabin(i:i)) < 48) GOTO 50
         END DO
         DO i = 8, 11
            IF (ichar(Ctabin(i:i)) > 57) GOTO 50
            IF (ichar(Ctabin(i:i)) < 48) GOTO 50
         END DO
         Ix = ((ichar(Ctabin(2:2)) - 48) * 1000 + (ichar(Ctabin(3:3)) - 48) * 100 &
               + (ichar(Ctabin(4:4)) - 48) &
               & * 10 &
               + (ichar(Ctabin(5:5)) - 48))
         IF (ichar(Ctabin(1:1)) == 45) Ix = -Ix
         Iy = ((ichar(Ctabin(8:8)) - 48) * 1000 + (ichar(Ctabin(9:9)) - 48) * 100 &
               + (ichar(Ctabin(10:10)) - 48) &
               & * 10 &
               + (ichar(Ctabin(11:11)) - 48))
         IF (ichar(Ctabin(7:7)) == 45) Iy = -Iy
         !   ***
         !   ***
         !   ** IF THE TABLET IS A TEK, 20 CHARACTER FORMAT
         !   ** CONTROL OF THE SUBROUTINE IS SENT HERE
         !   ***
      ELSE IF (ITblty == 4) THEN
         IF (ichar(Ctabin(7:7))/=44) GOTO 50
         IF (ichar(Ctabin(14:14))/=44) GOTO 50
         DO i = 2, 6
            IF (ichar(Ctabin(i:i)) > 57) GOTO 50
            IF (ichar(Ctabin(i:i)) < 48) GOTO 50
         END DO
         DO i = 9, 13
            IF (ichar(Ctabin(i:i)) > 57) GOTO 50
            IF (ichar(Ctabin(i:i)) < 48) GOTO 50
         END DO
         Ix = ((ichar(Ctabin(2:2)) - 48) * 10000 + (ichar(Ctabin(3:3)) - 48) * 1000 &
               + (ichar(Ctabin(4:4)) - 48) &
               & * 100 &
               + (ichar(Ctabin(5:5)) - 48) * 10 + (ichar(Ctabin(6:6)) - 48))
         IF (ichar(Ctabin(1:1)) == 45) Ix = -Ix
         Iy = ((ichar(Ctabin(9:9)) - 48) * 10000 + (ichar(Ctabin(10:10)) - 48) &
               & * 1000 + (ichar(Ctabin(11:11)) - 48) * 100 + (ichar(Ctabin(12:12)) - 48) &
               & * 10 + (ichar(Ctabin(13:13)) - 48))
         IF (ichar(Ctabin(8:8)) == 45) Iy = -Iy
         !   ***
         !   ***
         !   ** IF THE TABLET IS A TEK, 6 CHARACTER FORMAT
         !   ** CONTROL OF THE SUBROUTINE IS SENT HERE
         !   ***
      ELSE IF ((ITblty == 5) .OR. (ITblty == 1)) THEN
         Ix = ((ichar(Ctabin(5:5)) - 32) * 128 + (ichar(Ctabin(6:6)) - 32) * 4 &
               + mod(ichar(Ctabin(3:3)), 4))
         Iy = ((ichar(Ctabin(2:2)) - 32) * 128 + (ichar(Ctabin(4:4)) - 32) * 4 &
               + mod((ichar(Ctabin(3:3)) / 4), 4)&
               & )
      END IF
      RETURN
      !   ***
      !   ***
      !   ** BAD POINT TRY AGAIN
      !   ***
      50 Istat = -1
      RETURN
   END IF
END SUBROUTINE prtcr1
