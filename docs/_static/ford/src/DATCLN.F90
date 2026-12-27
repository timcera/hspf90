SUBROUTINE datcln(Julin, Intime, Julout, Ioutim)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Julin
   INTEGER, INTENT(IN) :: Intime
   INTEGER(KIND=INT32), INTENT(OUT) :: Julout
   INTEGER, INTENT(OUT) :: Ioutim
   !
   ! End of declarations
   !

   !     THIS ROUTINE CLEANS UP THE DATE AND MINUTES
   !     SO THAT IOUTIM IS NEVER
   !     GREATER THAN 1440 (THE NUMBER OF MINUTES PER DAY)

   IF (Intime > 1440) THEN
      Julout = Julin + Intime / 1440
      Ioutim = mod(Intime, 1440)
   ELSE IF (Intime < 0) THEN
      Julout = Julin + Intime / 1440 - 1
      Ioutim = mod(Intime, 1440) + 1440
   ELSE
      Julout = Julin
      Ioutim = Intime
   END IF

   IF (Ioutim == 0) THEN
      Julout = Julout - 1
      Ioutim = 1440
   END IF

END SUBROUTINE datcln
