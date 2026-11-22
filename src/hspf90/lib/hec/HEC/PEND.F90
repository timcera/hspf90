SUBROUTINE pend
   IMPLICIT NONE
   INCLUDE 'PFILES.H'
   INCLUDE 'PNUMS.H'
   INCLUDE 'PERROR.H'
   INCLUDE 'PTAB.H'
   !
   ! COMMON variable declarations
   !
   LOGICAL :: LTabex
   COMMON /tabexi/ LTabex
   EXTERNAL chrfl1, chrwt, waits
   !
   ! End of declarations
   !

   !       SUBROUTINE 'PEND' IS THE SUBROUTINE CALLED BY THE USER AT THE
   !       END OF HIS PROGRAM.  THE SUBROUTINE CLEANS UP AFTER PREAD, THAT
   !       IS, IT CLOSES ALL OPENED FILES AND RESETS THE SYSTEM PROMT.

   !ADD C.PFILES
   !ADD C.PNUMS
   !ADD C.PERROR
   !ADD C.PTAB

   IF (CTrmty == "ASY") THEN
      IF (ITblty == 5) THEN
         CALL chrwt(IKb, char(27) // "%!0" // char(27) // "ID8" // char(27) // "%!1", 12)
         CALL waits(0.5)
         CALL chrfl1()
      END IF
   END IF

   IF (ISct > 0) CLOSE(UNIT = ISct)
   IF (IFun > 0) CLOSE(UNIT = IFun)
   IF (IMac > 0) CLOSE(UNIT = IMac)
   IF (IMen > 0) CLOSE(UNIT = IMen)
   IF (ILog > 0) CLOSE(UNIT = ILog)
   IF (IScn > 0) CLOSE(UNIT = IScn)

END SUBROUTINE pend
