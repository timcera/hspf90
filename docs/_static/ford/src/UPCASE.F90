SUBROUTINE upcase(Cline)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cline
   !
   ! Local variable declarations
   !
   INTEGER :: i, ilen, jch
   !
   ! End of declarations
   !

   !     ROUTINE TO CONVERT LOWER CASE CHARACTER TO UPPER CASE

   ilen = len(Cline)

   !     LOOP TO TEST EACH CHARACTER IN THE LINE.  IF CHARACTER IS
   !     IN LOWER CASE RANGE THEN CHANGE TO UPPER CASE.

   DO i = 1, ilen
      jch = ichar(Cline(i:i))
      IF ((jch > 96) .AND. (jch < 123)) Cline(i:i) = char(jch - 32)
   END DO

END SUBROUTINE upcase
