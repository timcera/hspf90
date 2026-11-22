SUBROUTINE hol2ch(Ihol, Chr, Nwords)
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Ihol
   CHARACTER(*) :: Chr
   INTEGER, INTENT(IN) :: Nwords
   !
   ! Local variable declarations
   !
   INTEGER :: kwords, ncmw
   EXTERNAL bkdatw, hec_abort, holchr
   !
   ! End of declarations
   !

   !     TRANSFER HOLLERITH IHOL TO CHARACTER CHR ON WORD BOUNDARIES
   !     NUMBER OF WORDS TO TRANSFER = NWORDS

   !     ***** A MACHINE DEPENDENT SUBROUTINE ******

   !     CHARACTER STR*(4)

   !     EQUIVALENCE (INT,STR)

   !     This code for machines where you may
   !     equivalence characters to integers.

   !     IBEG = 1
   ncmw = IWord(7)
   IF ((ncmw < 2) .OR. (ncmw > 10)) THEN
      !     WRITE ( 3, *) ' ERROR - BLOCK DATA BKDATW NOT LOADED'
      WRITE(6, *) " ERROR - BLOCK DATA BKDATW NOT LOADED"
      CALL hec_abort
      !     CALL BKDATW
   END IF

   !     DO 10 I=1,NWORDS
   !     INT = IHOL(I)
   !     IEND = IBEG + NCMW - 1
   !     CHR(IBEG:IEND) = STR(1:NCMW)
   !     IBEG = IEND + 1
   !10   CONTINUE

   kwords = Nwords * IWord(7)
   CALL holchr(Ihol, 1, kwords, Chr, 1)

   !     THIS CODE FOR NO ALTERNATIVES
   !     IHOL IS DECLARED *2
   !     KWORDS = NWORDS * IWORD(7)/2
   !     DO 10 I=1,KWORDS
   !     IPOS = (I*2) - 1
   !     CALL GETHOL (IHOL(I), 1, ICH)
   !     CHR(IPOS:IPOS) = CHAR(ICH)
   !     IPOS = IPOS + 1
   !     CALL GETHOL (IHOL(I), 2, ICH)
   !     CHR(IPOS:IPOS) = CHAR(ICH)
   !10   CONTINUE

END SUBROUTINE hol2ch
