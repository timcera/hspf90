FUNCTION lpopt(Copt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lpopt
   CHARACTER(*), INTENT(IN) :: Copt
   !
   ! Local variable declarations
   !
   CHARACTER(2) :: coptn
   CHARACTER(80) :: cparm
   INTEGER :: i, nfield, nparm
   INTEGER, DIMENSION(20) :: ibf, ief, ilf
   LOGICAL, SAVE :: lfirst
   EXTERNAL chrlnb, getcl, parsli, upcase
   !
   ! End of declarations
   !

   !     PROGRAM OPTION IS A LOGICAL FUNCTION TO TELL IF
   !     A OPTION CHARACTER IS USED IN THE EXECUTION.  FOR
   !     EXAMPLE IF PROGRAM IS EXCUTED BY:
   !         MYPROG.D or MYPROG -D
   !     THEN THE CALLS TO LPOPT YIELD:
   !         IF (LPOPT('D')) THEN .....   (LPOPT RETURNS TRUE)
   !         IF (LPOPT('F')) THEN .....   (LPOPT RETURNS FALSE)
   !     VALID OPTION CHARACTERS ARE THE LETTERS A-X.
   !     USER MUST DEFINE LPOPT AS A LOGICAL VARIABLE:
   !     LOGICAL LPOPT

   !     LOGICAL LOPT, LOP
   !     INTEGER IOP
   !     EQUIVALENCE (IOP,LOP)

   DATA lfirst/.TRUE./

   !     ICH = ICHAR (COPT)
   !     ICH = ICH - 64
   !     IF ((ICH.GT.24).OR.(ICH.LT.1)) GO TO 100

   !     CALL OPTION (IOP)
   !     IOP = IOP.ROTAT.-ICH
   !     LPOPT = LOP
   !     RETURN

   IF (lfirst) THEN
      lfirst = .FALSE.
      !     CALL CPARMS (CPARM, NPARM)
      cparm = " "
      CALL getcl(cparm)
      CALL chrlnb(cparm, nparm)
      IF (nparm == 0) GOTO 100
      CALL upcase(cparm(1:nparm))
      CALL parsli(cparm(1:nparm), 20, nfield, ibf, ief, ilf)
   END IF

   IF (nparm > 0) THEN
      coptn = "-" // Copt
      DO i = 1, nfield
         IF (cparm(ibf(i):ief(i)) == coptn) THEN
            lpopt = .TRUE.
            RETURN
         END IF
      END DO
   END IF

   !     ERROR CONDITION
   100 lpopt = .FALSE.
END FUNCTION lpopt
