SUBROUTINE zufpn(Ca, Na, Cb, Nb, Cc, Nc, Cd, Nd, Ce, Ne, Cf, Nf, Cpath, Npath, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(OUT) :: Ca
   INTEGER, INTENT(OUT) :: Na
   CHARACTER(*), INTENT(OUT) :: Cb
   INTEGER, INTENT(OUT) :: Nb
   CHARACTER(*), INTENT(OUT) :: Cc
   INTEGER, INTENT(OUT) :: Nc
   CHARACTER(*), INTENT(OUT) :: Cd
   INTEGER, INTENT(OUT) :: Nd
   CHARACTER(*), INTENT(OUT) :: Ce
   INTEGER, INTENT(OUT) :: Ne
   CHARACTER(*), INTENT(OUT) :: Cf
   INTEGER, INTENT(OUT) :: Nf
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ilen, np
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   EXTERNAL chrlnb, zupath
   !
   ! End of declarations
   !

   !     ZUFPN is a subroutine that takes a standard pathname and
   !     segments it into six pathname parts.

   !     CA, CB, CC, CD, CE, and CF are the character strings of the parts
   !     NA, NB, NC, ND, NE, and NF are the lengths of the PN part strings
   !     CPATH is the pathname character string
   !     NPATH is the length of the pathname string
   !     ISTAT is a status flag that is returned to the program

   !     Written by John Miwa at HEC, 1988.

   !     Declare variables

   CALL chrlnb(Cpath, ilen)
   np = min0(ilen, Npath)

   !     Get the positions of the pathname parts within the pathname string
   IF (np > 0) THEN
      CALL zupath(Cpath(1:np), ibpart, iepart, ilpart, Istat)
   ELSE
      DO i = 1, 6
         ilpart(i) = 0
      END DO
   END IF

   !     Assign the string lengths to the respective variables
   Na = ilpart(1)
   Nb = ilpart(2)
   Nc = ilpart(3)
   Nd = ilpart(4)
   Ne = ilpart(5)
   Nf = ilpart(6)

   !     Get each part string according to the values returned by ZUPATH
   !     Assign the parts to the respective names to be returned

   IF (Na > 0) THEN
      Ca = Cpath(ibpart(1):iepart(1))
   ELSE
      Ca = " "
   END IF

   IF (Nb > 0) THEN
      Cb = Cpath(ibpart(2):iepart(2))
   ELSE
      Cb = " "
   END IF

   IF (Nc > 0) THEN
      Cc = Cpath(ibpart(3):iepart(3))
   ELSE
      Cc = " "
   END IF

   IF (Nd > 0) THEN
      Cd = Cpath(ibpart(4):iepart(4))
   ELSE
      Cd = " "
   END IF

   IF (Ne > 0) THEN
      Ce = Cpath(ibpart(5):iepart(5))
   ELSE
      Ce = " "
   END IF

   IF (Nf > 0) THEN
      Cf = Cpath(ibpart(6):iepart(6))
   ELSE
      Cf = " "
   END IF

END SUBROUTINE zufpn
