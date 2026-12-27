FUNCTION lcopts(Copts, Chr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lcopts
   CHARACTER(*), INTENT(IN) :: Copts
   CHARACTER(1), INTENT(IN) :: Chr
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   ! ------
   ! ------ Check if CHR is found in COPTS
   ! ------ Return TRUE or FALSE
   ! ------

   i = index(Copts, Chr)

   IF (i == 0) THEN
      lcopts = .FALSE.
   ELSE
      lcopts = .TRUE.
   END IF

END FUNCTION lcopts
