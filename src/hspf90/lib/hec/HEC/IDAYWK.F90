FUNCTION idaywk(Jul)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: idaywk
   INTEGER(KIND=INT32), INTENT(INOUT) :: Jul
   !
   ! End of declarations
   !

   !     RETURN INTEGER DAY OF WEEK GIVEN JULIAN DAY
   !     WHERE JAN 1,1900 IS DAY 1
   !     RETURN 1=SUNDAY, ETC.

   idaywk = mod(Jul, 7) + 1

END FUNCTION idaywk
