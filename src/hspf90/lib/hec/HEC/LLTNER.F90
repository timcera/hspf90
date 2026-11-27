FUNCTION lltner(X, Y, Tol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lltner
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

   !            LOGICAL FUNCTION LLTNER (LESS THAN NEAR)
   !     THIS FUNCTION RETURNS TRUE OR FALSE (LOGICAL) ANSWERS
   !     IF X IS LESS THAN Y (BEYOND TOLERANCE TOL) ANSWER IS TRUE

   !     ******************************************************************

   lltner = .FALSE.
   r = Y - abs(Tol)
   IF (X < r) lltner = .TRUE.
END FUNCTION lltner
