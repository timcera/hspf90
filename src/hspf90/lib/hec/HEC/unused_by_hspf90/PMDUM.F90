SUBROUTINE pitab
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     DUMMY SUBROUTINE FOR PITAB

END SUBROUTINE pitab


SUBROUTINE prdmen(C, I)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(INOUT) :: C
   INTEGER, INTENT(OUT) :: I
   !
   ! End of declarations
   !

   !     DUMMY SUBROUTINE FOR PRDMEN

   I = -1
END SUBROUTINE prdmen


SUBROUTINE pslmen(C1, C2, I)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(INOUT) :: C1
   CHARACTER(1), INTENT(INOUT) :: C2
   INTEGER, INTENT(OUT) :: I
   !
   ! End of declarations
   !

   !     DUMMY SUBROUTINE FOR PSLMEN

   I = -1
END SUBROUTINE pslmen


SUBROUTINE panred(Iunit, Cpromp, Npromp, Cline, Nline)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   CHARACTER(*) :: Cpromp
   INTEGER, INTENT(INOUT) :: Npromp
   CHARACTER(*) :: Cline
   INTEGER, INTENT(INOUT) :: Nline
   EXTERNAL anread
   !
   ! End of declarations
   !

   !     DUMMY SUBROUTINE FOR PANRED

   CALL anread(Iunit, Cpromp, Npromp, Cline, Nline)
END SUBROUTINE panred
