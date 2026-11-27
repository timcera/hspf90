SUBROUTINE chrhol(C, Is, Nc, Ic, Js)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: C
   INTEGER, INTENT(IN) :: Is
   INTEGER, INTENT(IN) :: Nc
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Ic
   INTEGER, INTENT(IN) :: Js
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   EXTERNAL puthol
   !
   ! End of declarations
   !

   !     CONVERT FROM CHARACTER VARIABLE "C" TO AN ALPHANUMERIC
   !     VARIABLE IC (A3) AND COUNT "NC"
   !     BEGIN AT "IS" AND "JS" RESPECTIVELY.

   !     MAKE SURE IWORDS IS INITIALIZED
   !     IF (I.LT.0) CALL BKDATW

   !     MOVE EACH CHARACTER FROM C TO IC

   i = Is - 1
   DO j = Js, Js + Nc - 1
      i = i + 1
      CALL puthol(Ic, j, ichar(C(i:i)))
   END DO
END SUBROUTINE chrhol
