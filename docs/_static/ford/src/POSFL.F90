SUBROUTINE posfl(Ilfn, Iline, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ilfn
   INTEGER, INTENT(IN) :: Iline
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: c
   INTEGER :: i
   !
   ! End of declarations
   !

   !     CALL GIOPLW (ILFN,'23,DUMMY,ILINE-1,ISTAT)

   REWIND(Ilfn)

   DO i = 1, Iline - 1
      READ(Ilfn, 99001, ERR=99999, END=99999, IOSTAT=Istat) c
      99001 FORMAT(a)
   END DO
   Istat = 0

   99999 CONTINUE
END SUBROUTINE posfl
