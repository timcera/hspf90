SUBROUTINE holchr(Ic, Is, Nc, C, Js)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Ic
   INTEGER, INTENT(IN) :: Is
   INTEGER, INTENT(IN) :: Nc
   CHARACTER(*), INTENT(OUT) :: C
   INTEGER, INTENT(IN) :: Js
   !
   ! Local variable declarations
   !
   INTEGER :: i, ich, j
   EXTERNAL bkdatw, gethol
   !
   ! End of declarations
   !

   !     CONVERT FROM ALPHANUMERIC VARIABLE "IC" AND "NC" COUNT
   !     TO CHARACTER VARIABLE "C" .
   !     BEGIN AT "IS" AND "JS" RESPECTIVELY.

   !     MAKE SURE IWORDS IS INITIALIZED
   IF (Is < 0) CALL bkdatw

   !     MOVE EACH CHARACTER FROM C TO IC

   j = Js - 1
   DO i = Is, Is + Nc - 1
      j = j + 1
      CALL gethol(Ic, i, ich)
      C(j:j) = char(ich)
   END DO
END SUBROUTINE holchr
