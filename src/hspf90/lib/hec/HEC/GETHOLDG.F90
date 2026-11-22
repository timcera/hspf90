SUBROUTINE gethol(Istr, Ipos, Ich)
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(10) :: IWord
   COMMON /words / IWord
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(*) :: Istr
   INTEGER, INTENT(IN) :: Ipos
   INTEGER, INTENT(OUT) :: Ich
   !
   ! Local variable declarations
   !
   CHARACTER(10) :: cvar
   INTEGER :: ibyte, ivar, iwd, ncmw
   EXTERNAL bkdatw, hec_abort
   !
   ! End of declarations
   !

   !     Gets a Hollerith from ISTR, position IPOS and
   !     places it in the rightmost byte of zero filled ICH
   !     May cross work boundaries

   !     ***** THIS IS A MACHINE DEPENDENT ROUTINE ******

   !     For Lahey INT*4 code, we must use an INT*2 word!!
   !     INTEGER*2 ISTR(*)
   !     'CHEAT' BY EQUIVALENCING A INTEGER AND CHARACTER
   EQUIVALENCE(ivar, cvar)

   !     CHECK THAT WORDS HAS BEEN SET
   ncmw = IWord(7)
   IF ((ncmw < 2) .OR. (ncmw > 10)) THEN
      !     WRITE ( 3, *) ' ERROR - BLOCK DATA BKDATW NOT LOADED'
      WRITE(6, *) " ERROR - BLOCK DATA BKDATW NOT LOADED"
      CALL hec_abort
   END IF

   !     THIS CODE IS FOR MACHINES WHERE EQUIVALENCING CHARACTER
   !     AND INTEGER WORDS IS LEGAL

   !     CALCULATE THE WORD AND BYTE POSTION
   iwd = (Ipos - 1) / ncmw + 1
   ibyte = Ipos - ((iwd - 1) * ncmw)

   !     SUCK OUT THAT CHARACTER
   ivar = Istr(iwd)
   Ich = ichar(cvar(ibyte:ibyte))

   !     THIS CODE IS FOR MACHINES WHERE INTEGER AND CHARACTER
   !     CAN BE PASSED AS SAME ARGUMENT
   !     ICH = ICHAR(ISTR(IPOS))

   !     This code is where Boolean functions are available.
   !     An INTEGER*2 word must be legal

   !     KWORD = (IPOS-1)/2 + 1
   !     K = MOD(IPOS,2)

   !     IF (K.NE.0) THEN
   !     Move from the lowest byte
   !     ICH: 11111111 11111111 to 00000000 11111111
   !     ICH = IAND (ISTR(KWORD), 255)

   !     ELSE
   !     Move from the upper most byte
   !     ICH: 11111111 11111111 to 00000000 11111111
   !     ICH = ISHFT (ISTR(KWORD), -8)

   !     ENDIF

   !     Use math when no other method is available.
   !     This procedure will not work when the high order (8th) bit
   !     is set.  However, no ANSI characters use this bit, so it is ok
   !     as long as the hollerith have been preset to zeros!!

   !     KWORD = (IPOS-1)/2 + 1
   !     K = MOD(IPOS,2)

   !     IF (K.NE.0) THEN
   !     MOVE FROM LOWEST MOST BYTE
   !     JCH = ISTR(KWORD)/256
   !     JCH = JCH*256
   !     ICH = ISTR(KWORD) - JCH

   !     ELSE
   !     MOVE FROM THE UPPER MOST BYTE
   !     ICH = ISTR(KWORD)/256

   !     ENDIF

END SUBROUTINE gethol
