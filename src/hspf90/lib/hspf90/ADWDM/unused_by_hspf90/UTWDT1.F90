! FUNCTION wstgcl was moved from '../UTWDT1.F90'
FUNCTION wstgcl(Stmin, Stsec, Tunits, Tstep, Nov)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calculate a block control word for space-time type data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stmin
   INTEGER, INTENT(IN) :: Stsec
   INTEGER, INTENT(IN) :: Tunits
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Nov

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STMIN  - starting time of group-minutes, 0 <= STMIN <= 60
   !  STSEC  - starting time of group-seconds, 0 <= STSEC <= 60
   !  TUNITS - time units of group, 0 <= TUNITS <= 7
   !  TSTEP  - time step of group, 0 <= STMIN <= 63
   !  NOV    - number of values in group, 0 < STMIN <= 1023

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: gcw

   !  + + + FUNCTIONS + + +
   INTEGER :: wstgcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Stmin < 0 .OR. Stmin > 60 .OR. Stsec < 0 .OR. Stsec > 60 .OR. Tunits < 0 .OR. Tunits > 7 &
         .OR. &
         & Tstep < 0 .OR. Tstep > 63 .OR. Nov <= 0 .OR. Nov > 1023) THEN
      !     bad parameter, cant make group info control word
      gcw = 0
   ELSE
      gcw = Stmin * 33554432 + Stsec * 524288 + Tunits * 65536 + Tstep * 1024 + Nov
   END IF

   wstgcl = gcw

END FUNCTION wstgcl
