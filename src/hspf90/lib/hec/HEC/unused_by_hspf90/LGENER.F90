FUNCTION lgener(X, Y, Tol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lgener
   REAL, INTENT(IN) :: X
   REAL, INTENT(IN) :: Y
   REAL, INTENT(IN) :: Tol
   !
   ! Local variable declarations
   !
   REAL :: r
   !
   ! End of declarations
   !

   !     ******************************************************************

   !           LOGICAL FUNCTION LGENER  (GREATER OR EQUAL NEAR)
   !     THIS FUNCTION RETURNS TRUE OR FALSE (LOGICAL) ANSWERS
   !     IF X IS GREATER THAN OR EQUAL TO Y (WITHIN TOLERANCE TOL)
   !     ANSWER IS TRUE

   !     ******************************************************************

   lgener = .FALSE.
   r = Y - abs(Tol)
   IF (X >= r) lgener = .TRUE.
END FUNCTION lgener
