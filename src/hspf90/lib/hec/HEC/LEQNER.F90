FUNCTION leqner(X, Y, Tol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: leqner
   REAL, INTENT(IN) :: X
   REAL, INTENT(IN) :: Y
   REAL, INTENT(IN) :: Tol
   !
   ! End of declarations
   !

   !     ******************************************************************

   !                LOGICAL FUNCTION LEQNER (EQUAL NEAR)
   !     THIS FUNCTION RETURNS TRUE OR FALSE (LOGICAL) ANSWERS
   !     IF X IS NEAR Y (WITHIN TOLERANCE TOL) ANSWER IS TRUE

   !     ******************************************************************

   leqner = .TRUE.
   IF (abs(X - Y) > Tol) leqner = .FALSE.
END FUNCTION leqner
