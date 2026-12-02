SUBROUTINE zrdpn(Iunit, Ipos, Inumb, Cpath, Npath)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   INTEGER(KIND=INT32), INTENT(OUT) :: Ipos
   INTEGER(KIND=INT32), INTENT(INOUT) :: Inumb
   REAL, INTENT(INOUT) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: ctag
   LOGICAL :: lend
   EXTERNAL zrdpat
   !
   ! End of declarations
   !

   !     Obsolete subroutine.  Use ZRDPAT instead.

   CALL zrdpat(Iunit, Ipos, Inumb, ctag, Cpath, Npath, lend)
   IF (lend) Ipos = 100000

END SUBROUTINE zrdpn
