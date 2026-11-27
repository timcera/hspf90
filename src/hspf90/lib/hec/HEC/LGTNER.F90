FUNCTION lgtner(X, Y, Tol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lgtner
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

   !        LOGICAL FUNCTION LGTNER (GREATER THAN NEAR)
   !     THIS FUNCTION RETURNS TRUE OR FALSE (LOGICAL) ANSWERS
   !     IF X IS GREATER THAN Y (BEYOND TOLERANCE TOL) ANSWER IS TRUE

   !     ******************************************************************

   lgtner = .FALSE.
   r = Y + abs(Tol)
   IF (X > r) lgtner = .TRUE.
END FUNCTION lgtner
