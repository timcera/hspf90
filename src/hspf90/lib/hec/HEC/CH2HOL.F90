SUBROUTINE ch2hol(Chr, Ihol, Nwords)
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Chr
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Ihol
   INTEGER, INTENT(IN) :: Nwords
   !
   ! Local variable declarations
   !
   INTEGER :: kwords, ncmw
   EXTERNAL bkdatw, chrhol, hec_abort
   !
   ! End of declarations
   !

   !     TRANSFER CHARACTER CHR TO HOLLERITH ON WORD BOUNDARIES
   !     NUMBER OF WORDS TO TRANSFER = NWORDS

   !     ***** A MACHINE DEPENDENT SUBROUTINE ******
   !     NOTE: CHANGE THIS PARAMETER STATEMENT FOR THE CORRECT
   !           NUMBER OF CHARACTERS PER MACHINE WORD

   !     EQUIVALENCE (IINT,SSTR)

   !     THIS CODE FOR MACHINES WHERE YOU MAY
   !     EQUIVALENCE CHARACTERS AND INTEGERS

   ncmw = IWord(7)
   IF ((ncmw < 2) .OR. (ncmw > 10)) THEN
      WRITE(6, *) " ERROR - BLOCK DATA BKDATW NOT LOADED"
      CALL hec_abort
      !     CALL BKDATW
   END IF

   !     IBEG = 1
   !     DO 10 I=1,NWORDS
   !     IEND = IBEG + NCMW - 1
   !     SSTR(1:NCMW) = CHR(IBEG:IEND)
   !     IHOL(I) = IINT
   !     IBEG = IEND + 1
   !10   CONTINUE

   kwords = Nwords * IWord(7)
   CALL chrhol(Chr, 1, kwords, Ihol, 1)

   !     THIS CODE FOR NO ALTERNATIVES
   !     IHOL IS DECLARED *2
   !     KWORDS = NWORDS * IWORD(7) / 2
   !     DO 10 I=1,KWORDS
   !     GET EACH BYTE
   !     IPOS = (I*2) - 1
   !     CALL PUTHOL (IHOL(I), 1, ICHAR(CHR(IPOS:IPOS)))
   !     IPOS = IPOS + 1
   !     CALL PUTHOL (IHOL(I), 2, ICHAR(CHR(IPOS:IPOS)))
   !10   CONTINUE

END SUBROUTINE ch2hol
