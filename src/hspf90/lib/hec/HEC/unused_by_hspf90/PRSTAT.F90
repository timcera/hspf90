SUBROUTINE prstat(Lflag, Chcom, Chfunc)
   USE hec_pchar_state
   USE hec_plflag_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   LOGICAL, INTENT(OUT), DIMENSION(6) :: Lflag
   CHARACTER(1), INTENT(OUT) :: Chcom
   CHARACTER(1), INTENT(OUT) :: Chfunc
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PRSTAT' SIMPLY IDENTIFIES AND STORES THE
   !        STATUS OF PREAD COMMANDS AND CONTROL CHARACTERS.  THE
   !        STATUS OF THE COMMANDS ARE STORED IN A BOOLEAN
   !        AND THE CONTROL CHARACTERS FOR COMMENTS AND FUNCTIONS
   !        IN CHARACTER VARIABLES.

   !ADD C.PCHAR
   !ADD C.PLFLAG

   !   ***
   !   ***
   !   ***
   Lflag(1) = LMacro
   Lflag(2) = LMenu
   Lflag(3) = LEcho
   Lflag(4) = LFun
   Lflag(5) = LLearn
   Lflag(6) = LLog
   Chcom = CSpl(1:1)
   Chfunc = CSpl(4:4)
END SUBROUTINE prstat
