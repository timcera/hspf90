SUBROUTINE dkbfcl(Ih, Ib, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ih
   INTEGER, INTENT(INOUT), DIMENSION(2058) :: Ib
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: n, ntt
   EXTERNAL closf, writf
   !
   ! End of declarations
   !

   !     CLOSE THE FILE AFTER DUMPING BUFFER

   !     CHECK FOR WRITE BUFFER

   IF (Ib(6) < 0) THEN

      !     CHECK FOR NON-EMPTY BUFFER

      IF (Ib(5) > Ib(4)) THEN
         n = Ib(5) - Ib(4)
         CALL writf(Ih, Ib(Ib(2)), n, Istat, ntt)
         IF (n/=ntt) THEN
            Istat = -1
            RETURN
         END IF
      END IF
   END IF
   Ib(1) = 0
   CALL closf(Ih, Istat)
END SUBROUTINE dkbfcl
