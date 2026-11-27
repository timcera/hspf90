FUNCTION ictime(Jul1, Itime1, Jul2, Itime2)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: ictime
   INTEGER(KIND=INT32), INTENT(IN) :: Jul1
   INTEGER(KIND=INT32), INTENT(IN) :: Itime1
   INTEGER(KIND=INT32), INTENT(IN) :: Jul2
   INTEGER(KIND=INT32), INTENT(IN) :: Itime2
   !
   ! Local variable declarations
   !
   INTEGER :: it1, it2
   INTEGER(KIND=INT32) :: jl1, jl2
   EXTERNAL datcll
   !
   ! End of declarations
   !

   !     Compares if one date/time pair is before, the same as, or
   !     after another

   !     INTEGER*6 ITIME1, ITIME2

   IF ((Itime1 > 1440) .OR. (Itime1 <= 0)) THEN
      CALL datcll(Jul1, Itime1, jl1, it1)
   ELSE
      jl1 = Jul1
      it1 = Itime1
   END IF

   IF ((Itime2 > 1440) .OR. (Itime2 <= 0)) THEN
      CALL datcll(Jul2, Itime2, jl2, it2)
   ELSE
      jl2 = Jul2
      it2 = Itime2
   END IF

   IF (jl1 < jl2) THEN
      ictime = -1
   ELSE IF (jl1 == jl2) THEN
      IF (it1 < it2) THEN
         ictime = -1
      ELSE IF (it1 == it2) THEN
         ictime = 0
      ELSE
         ictime = 1
      END IF
   ELSE
      ictime = 1
   END IF

END FUNCTION ictime
