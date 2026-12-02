SUBROUTINE perr
   USE hec_pfiles_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! End of declarations
   !

   !       SUBROUTINE 'PERR' IS THE CONTINGENCY SUBROUTINE FOR PREAD.
   !       IF AN ERROR IS ENCOUNTERED WHILE IN THE PREAD PROCESS,
   !       PERR IS CALLED AND IN TURN CLOSES ALL OPENED FILES AND
   !       RESETS THE SYSTEM PROMPT.

   !ADD C.PFILES
   !ADD C.PNUMS
   !ADD C.PERROR
   !ADD C.PTAB

   IF (ISct/=-1) CLOSE(UNIT = ISct)
   IF (IFun/=-1) CLOSE(UNIT = IFun)
   IF (IMac/=-1) CLOSE(UNIT = IMac)
   IF (IMen/=-1) CLOSE(UNIT = IMen)
   IF (ILog/=-1) CLOSE(UNIT = ILog)
   IF (IScn/=-1) CLOSE(UNIT = IScn)

END SUBROUTINE perr
