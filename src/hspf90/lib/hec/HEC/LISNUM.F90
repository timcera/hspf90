FUNCTION lisnum(Cstrng)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lisnum
   CHARACTER(*) :: Cstrng
   !
   ! Local variable declarations
   !
   INTEGER :: ilen, ival
   INTEGER, EXTERNAL :: nscan
   !
   ! End of declarations
   !

   !     This logical function returns .TRUE. if CSTRNG contains
   !     the ASCII representation of a number exclusively.

   ilen = len(Cstrng)
   ival = nscan(Cstrng, 1, ilen, " -+.0123456789", 1, 14)
   IF (ival == 0) THEN
      lisnum = .TRUE.
   ELSE
      lisnum = .FALSE.
   END IF

END FUNCTION lisnum
