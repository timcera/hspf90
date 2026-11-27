SUBROUTINE pufwca(Cchar, Iatt, Irow, Icol, Ncols, Nrows)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cchar
   INTEGER, INTENT(INOUT) :: Iatt
   INTEGER, INTENT(IN) :: Irow
   INTEGER, INTENT(INOUT) :: Icol
   INTEGER, INTENT(INOUT) :: Ncols
   INTEGER, INTENT(IN) :: Nrows
   !
   ! Local variable declarations
   !
   INTEGER :: j
   EXTERNAL pufca
   !
   ! End of declarations
   !

   DO j = Irow, Irow + Nrows - 1
      CALL pufca(Cchar, Iatt, Ncols, j, Icol)
   END DO

END SUBROUTINE pufwca
