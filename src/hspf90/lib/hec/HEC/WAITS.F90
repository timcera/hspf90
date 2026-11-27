SUBROUTINE waits(Secs)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Secs
   !
   ! Local variable declarations
   !
   REAL :: ihund, jhund
   REAL :: t
   !
   ! End of declarations
   !

   !     WAIT THE SPECIFIED # OF SECONDS
   !     I=SECS*120.0
   !     CALL WAIT (I,0,K)

   !     CALL CBTIME(IHUND)
   CALL CPU_TIME(ihund)
   Loop_1_1: DO
      !     CALL CBTIME(JHUND)
      CALL CPU_TIME(jhund)
      t = (jhund - ihund) * 0.01
      IF (t >= Secs) EXIT Loop_1_1
   END DO Loop_1_1
END SUBROUTINE waits
