SUBROUTINE attsub(Cdfalt, Cdfsub, Ndfalt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cdfalt
   CHARACTER(*), INTENT(OUT) :: Cdfsub
   INTEGER, INTENT(OUT) :: Ndfalt
   !
   ! Local variable declarations
   !
   CHARACTER(4), SAVE :: fmt
   INTEGER :: j, k, num
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------
   !  SUBSTITUTE RECOGNIZED NAMES TO SYSTEM DEPENDENT NAMES.
   !-----------------------------------------------------------------------

   !     CHARACTER CDFARY(50)*4

   !     DATA CDFARY/'W1','W2','W3','W4','W5','W6','W7','W8','W9','W0',
   !    +            'T1','T2','T3','T4','T5','T6','T7','T8','T9','T0',
   !    +            'S1','S2','S3','S4','S5','S6','S7','S8','S9','S0',
   !    +            'U1','U2','U3','U4','U5','U6','U7','U8','U9','U0',
   !    +            'H1','H2','H3','H4','H5','H6','H7','H8','H9','H0'/

   DATA fmt/"(IX)"/

   Cdfsub = Cdfalt

   !-----------------------------------------------------------------------
   !  CHANGE 'STDIN' TO APPROPRIATE STANDARD INPUT NAME.
   !-----------------------------------------------------------------------

   IF (Cdfalt(1:Ndfalt) == "STDIN") THEN

      Cdfsub = "CON"

      !       CDFSUB = 'stdin'
      !       NDFALT = 5

      !       CDFSUB='*0'
      !       NDFALT=2

      Ndfalt = 3

      !-----------------------------------------------------------------------
      !  CHANGE 'STDOUT' TO APPROPRIATE STANDARD OUTPUT NAME.
      !-----------------------------------------------------------------------

   ELSE IF (Cdfalt(1:Ndfalt) == "STDOUT") THEN

      Cdfsub = "CON"

      !       CDFSUB = 'stdout'
      !       NDFALT = 6

      !       CDFSUB='*3'
      !       NDFALT=2

      Ndfalt = 3

      !-----------------------------------------------------------------------
      !  CREATE SCRATCH FILE USING PASSED NAME
      !-----------------------------------------------------------------------

   ELSE IF (Ndfalt > 7) THEN
      IF (Cdfalt(1:7) == "SCRATCH") THEN
         k = index(Cdfalt(1:Ndfalt), ".")
         IF (k == 0) THEN

            !-----------------------------------------------------------------------
            !  CHANGE 'SCRATCHN' -- TO SCRATCH.001 TO .999 FOR THE PC'S
            !                       TO WORK FILES W1 TO H0 ON THE HARRIS
            !-----------------------------------------------------------------------

            j = Ndfalt - 7

            WRITE(fmt(3:3), "(I1)") j
            READ(Cdfalt(8:Ndfalt), fmt) num

            WRITE(Cdfsub, 99001) num
            99001 FORMAT("SCRATCH.", i3.3)
            Ndfalt = 11

            !         CDFSUB = CDFARY(NUM)
            !         NDFALT=NINDXR(CDFSUB,' ')

         END IF
      END IF
   END IF

END SUBROUTINE attsub
