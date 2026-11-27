FUNCTION llener(X, Y, Tol)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: llener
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

   !        LOGICAL FUNCTION LLENER  (LESS OR EQUAL NEAR)
   !     THIS FUNCTION RETURNS TRUE OR FALSE (LOGICAL) ANSWERS
   !    IF X IS LESS THAN OR EQUAL Y (WITHIN TOLERANCE TOL) ANSWER IS TRUE

   !     ******************************************************************

   llener = .FALSE.
   r = Y + abs(Tol)
   IF (X <= r) llener = .TRUE.
END FUNCTION llener
