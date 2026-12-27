SUBROUTINE pgfscn(Cfield, Cfmt, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cfield
   CHARACTER(*), INTENT(IN) :: Cfmt
   INTEGER, INTENT(INOUT) :: Ival
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   ! ------
   ! ------ Check a field for valid reading with supplied format
   ! ------ If invalid, return neg ASCII code of right most character
   ! ------

   READ(Cfield, FMT=Cfmt, ERR=100) Ival
   RETURN
   ! ------ Error, set field to - ASCII code
   100 i = len(Cfield)
   Ival = -ichar(Cfield(i:i))
END SUBROUTINE pgfscn
