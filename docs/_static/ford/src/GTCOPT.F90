SUBROUTINE gtcopt(Cline, Copt, Nchrs)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cline
   CHARACTER(*), INTENT(OUT) :: Copt
   INTEGER, INTENT(OUT) :: Nchrs
   !
   ! Local variable declarations
   !
   INTEGER :: i, n
   !
   ! End of declarations
   !

   ! ------
   ! ------ Look for ".abc" options in the string CLINE
   ! ------ If you find them, move to COPT and blank area
   ! ------ Return # of options found in NCHRS
   ! ------

   i = index(Cline, ".")
   ! ------
   IF (i/=0) THEN
      n = len(Cline)
      Copt = Cline(i + 1:n)
      Cline(i:n) = " "
      Nchrs = n - i + 1
      ! ------
   ELSE
      Nchrs = 0
      Copt = " "
   END IF
   ! ------
END SUBROUTINE gtcopt
