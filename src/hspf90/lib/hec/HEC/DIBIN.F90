SUBROUTINE dibin(Iunit, Numb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: IBPERW = 16
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   INTEGER, INTENT(IN) :: Numb
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(IBPERW) :: cval
   INTEGER :: j, jval, k, kval
   !
   ! End of declarations
   !

   !     DISPLAYS NUMBER NUMB AS BINARY (TO UNIT IUNIT)

   !     PARAMETER (IBPERW=24)
   !     PARAMETER (IBPERW=32)

   DO j = 1, IBPERW
      jval = Numb
      k = j - IBPERW
      !     KVAL = JVAL.SHIFT.K
      kval = ishft(jval, k)
      !     KVAL = KVAL.AND.1
      kval = iand(kval, 1)
      IF (kval == 1) THEN
         cval(j:j) = "1"
      ELSE
         cval(j:j) = "0"
      END IF
   END DO

   !     WRITE ( IUNIT, 40) CVAL(1:8),CVAL(9:16),CVAL(17:24),CVAL(25:32)
   WRITE(Iunit, 99001) cval(1:8), cval(9:16)
   !     WRITE ( IUNIT, 40) CVAL(1:8), CVAL(9:16), CVAL(17:24)
   99001 FORMAT(" VALUE = ", 5(a8, 2X))

END SUBROUTINE dibin
