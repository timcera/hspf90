SUBROUTINE datcll(Julin, Intime, Julout, Ioutim)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Julin
   INTEGER(KIND=INT32), INTENT(IN) :: Intime
   INTEGER(KIND=INT32), INTENT(OUT) :: Julout
   INTEGER, INTENT(OUT) :: Ioutim
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: i1440, itemp
   !
   ! End of declarations
   !

   !     DATE CLEAN LARGE

   !     THIS ROUTINE CLEANS UP THE DATE AND OFFSETS BY INCREMENTING
   !     JULIN AND INTIME BY MINS MINUTES SO THAT IOUTIM IS NEVER
   !     GREATER THAN 1440 (THE NUMBER OF MINUTES PER DAY)
   !     The input time (INTIME) is given as an integer*6 or *4 number
   !     The output time is an Integer*3 or *2 number

   !     INTEGER*6 INTIME, I1440

   i1440 = 1440

   IF (Intime > i1440) THEN
      Julout = Julin + Intime / i1440
      !     IOUTIM = MOD2 (INTIME,I1440)
      itemp = mod(Intime, i1440)
      Ioutim = itemp
   ELSE IF (Intime < 0) THEN
      Julout = Julin + Intime / i1440 - 1
      !     IOUTIM = MOD2 (INTIME,I1440) + I1440
      itemp = mod(Intime, i1440) + i1440
      Ioutim = itemp
   ELSE
      Julout = Julin
      Ioutim = Intime
   END IF

   IF (Ioutim == 0) THEN
      Julout = Julout - 1
      Ioutim = 1440
   END IF

END SUBROUTINE datcll
