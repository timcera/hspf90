SUBROUTINE chrblk(Cstr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(OUT) :: Cstr
   !
   ! End of declarations
   !

   !     Blanks out string CSTR

   Cstr = " "
END SUBROUTINE chrblk
