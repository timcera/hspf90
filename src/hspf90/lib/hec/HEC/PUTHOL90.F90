SUBROUTINE puthol(Istr, Ipos, Ich)
   USE hec_word_state, ONLY: IWord
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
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
