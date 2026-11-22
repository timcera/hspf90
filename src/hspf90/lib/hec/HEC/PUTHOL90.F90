SUBROUTINE puthol(Istr, Ipos, Ich)
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Istr
   INTEGER, INTENT(IN) :: Ipos
   INTEGER, INTENT(IN) :: Ich
   !
   ! Local variable declarations
   !
   INTEGER :: kch, kword, mask, ncmw, shift
   EXTERNAL bkdatw, hec_abort
   !
   ! End of declarations
   !

   !     Takes the rightmost byte of integer ICH, and places
   !     it in position IPOS of hollerith ISTR.
   !     May cross work boundaries

   !     ***** THIS IS A MACHINE DEPENDENT ROUTINE ******

   !     CHECK THAT WORDS HAS BEEN SET
   ncmw = IWord(7)
   IF ((ncmw < 2) .OR. (ncmw > 4)) THEN
      !     WRITE ( 3, *) ' ERROR-BLOCK DATA BKDATW NOT LOADED'             H
      WRITE(6, *) " ERROR-BLOCK DATA BKDATW NOT LOADED"
      CALL hec_abort
   END IF

   !     Pack the byte into the integer word using the configured word width.
   kword = (Ipos - 1) / ncmw + 1
   shift = 8 * mod(Ipos - 1, ncmw)
   mask = ishft(255, shift)
   kch = ishft(iand(Ich, 255), shift)
   Istr(kword) = ior(iand(Istr(kword), not(mask)), kch)

END SUBROUTINE puthol
BLOCKDATA bkdat
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! End of declarations
   !
   !  SUBROUTINE BKDATW

   !  BLOCK DATA TO SET COMMON BLOCK WORDS

   !  IWORD(1) - NCPW-NUMBER OF CHAR PER PHYSICAL WORD
   !  IWORD(2) - NCLW-NUMBER OF CHAR PER LOGICAL WORD
   !  IWORD(3) - NBCH-NUMBER OF BITS PER CHARACTER
   !  IWORD(4) - MASKA-CHARACTER MASK
   !  IWORD(5) - MAS-COMPLEMENT OF MASKA
   !  IWORD(6) - NBMW-NUMBER OF BITS PER MACHINE WORD
   !  IWORD(7) - NCMW-NUMBER OF CHARACTERS PER MACHINE WORD
   !  IWORD(8) - INTEGD-NUMBER OF SINGLE INTEGER WORDS IN
   !  DOUBLE INTEGER WORD
   !  IWORD(9) - IREALS-NUMBER OF SINGLE INTEGER WORDS IN
   !  SINGLE REAL WORD
   !  IWORD(10) - IREALD-NUMBER OF SINGLE INTEGER WORDS IN
   !  DOUBLE REAL WORD

   !  DATA FOR HARRIS
   !  DATA IWORD/3, 6, 8, '377, '77777400, 24, 3, 2, 2, 4/
   !  DATA FOR CDC
   !  DATA IWORD/10, 10, 6, 77B, 77777777777777777700B, 60, 10, 1, 1, 2/
   !  DATA FOR Unix 32 bit machines
   !  DATA IWORD/4, 4, 8, 0, 0, 32, 4, 1, 1, 2/
   !  DATA FOR IBM-PC USING MS DOS WITH 4 BYTE WORDS
   !  DATA IWORD/4, 4, 8, 0, 0, 32, 4, 1, 1, 2/
   !  DATA FOR IBM-PC USING MS FORTRAN WITH 2 BYTE WORDS
   !@@@      DATA IWORD/2, 4, 8, 0, 0, 16, 2, 2, 2, 4/
   !  DATA FOR IBM
   !  DATA IWORD/4, 4, 8, ZFF, ZFFFFFF00, 32, 4, 1, 1, 2/

   !  RETURN
END BLOCKDATA bkdat
