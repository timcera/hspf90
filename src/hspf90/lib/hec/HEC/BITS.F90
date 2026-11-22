SUBROUTINE bits(Iarray, Ibitno, Iset, Lget)
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(8) :: IWds
   INTEGER :: NCmw, NCpw
   COMMON /words / NCmw, NCpw, IWds
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iarray
   INTEGER, INTENT(IN) :: Ibitno
   INTEGER, INTENT(OUT) :: Iset
   LOGICAL, INTENT(INOUT) :: Lget
   !
   ! Local variable declarations
   !
   INTEGER :: ibyte, isav, nbitp
   LOGICAL, EXTERNAL :: lbtest
   EXTERNAL gethol, puthol
   !
   ! End of declarations
   !

   !     Get or set bit.  If change, then
   !     change bit IBITNO of IARRAY on (if ISET=1), or
   !     off (if ISET=0).

   ! --- DETERMINE BIT AND BYTE POSITION OF 'IBITNO' IN ARRAY IN 'IARRAY'

   ibyte = ((Ibitno - 1) / 8) + 1
   nbitp = Ibitno - ((ibyte - 1) * 8) - 1
   IF (nbitp <= -1) nbitp = 7

   ! --- SINCE BYTES ARE STORED IN REVERSE ORDER IN HARRIS INTEGER*6
   ! --- WORDS, DETERMINE THE NEW BYTE POSITION FOR INTEGER*6

   !     IWRD = ((IBITNO - 1) / (8*NCPW)) + 1
   !     IBYTE = (2 * IWRD * NCPW) - IBYTE - 5

   ! --- KNOWING THE PROPER BIT AND BYTE POSITION OF 'IBITNO' IN 'IARRAY',
   ! --- CLEAR THE BIT

   CALL gethol(Iarray, ibyte, isav)

   IF (.NOT.(Lget)) THEN

      IF (Iset == 0) THEN
         isav = ibclr(isav, nbitp)
      ELSE
         isav = ibset(isav, nbitp)
      END IF
      CALL puthol(Iarray, ibyte, isav)

   ELSE IF (lbtest(isav, nbitp)) THEN
      Iset = 1
   ELSE
      Iset = 0

   END IF

END SUBROUTINE bits
