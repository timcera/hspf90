SUBROUTINE rbell
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL chrwt1
   !
   ! End of declarations
   !

   !     Rings the Bell at the Terminal

   !     LOGICAL LFIRST
   !     DATA LFIRST /.TRUE./

   !     IF (LFIRST) THEN
   !     CALL LFN ( 3, IPDN)
   !     LFIRST = .FALSE.
   !     ENDIF

   !     IF (IPDN.GT.0) CALL CHRWT (3, CHAR(07), 1)
   CALL chrwt1(char(07), 1)

END SUBROUTINE rbell
