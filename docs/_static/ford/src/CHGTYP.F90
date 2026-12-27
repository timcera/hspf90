SUBROUTINE chgtyp(R1, R2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: R1
   REAL, INTENT(OUT) :: R2
   !
   ! End of declarations
   !

   !     Simple conversion of real info store in an integer array
   !     into a real word, or visa-versa.

   R2 = R1

END SUBROUTINE chgtyp
