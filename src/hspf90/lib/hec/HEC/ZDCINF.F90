SUBROUTINE zdcinf(Jcomp, Base, Lbase, Isize, Idcpre, Istat)
   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   INCLUDE 'ZDSSDC.H'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Jcomp
   REAL, INTENT(INOUT) :: Base
   LOGICAL, INTENT(INOUT) :: Lbase
   INTEGER, INTENT(INOUT) :: Isize
   INTEGER, INTENT(INOUT) :: Idcpre
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   LOGICAL :: ldelta, lrpeat, lsigdt
   INTEGER :: nelms, nrept
   EXTERNAL dhinfo
   !
   ! End of declarations
   !

   !     Gets data compression information from last call to ZRRTSX

   !ADD C.ZDSSDC

   IF (NDch > 0) THEN
      CALL dhinfo(IDch, NDch, Jcomp, nrept, Base, Lbase, nelms, Isize, Idcpre, lrpeat, ldelta, &
            & lsigdt, Istat)
   ELSE
      Istat = -1
   END IF

END SUBROUTINE zdcinf
