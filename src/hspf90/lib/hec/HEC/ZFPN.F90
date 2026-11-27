SUBROUTINE zfpn(Ca, Na, Cb, Nb, Cc, Nc, Cd, Nd, Ce, Ne, Cf, Nf, Cpath, Npath)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Ca
   INTEGER, INTENT(IN) :: Na
   CHARACTER(*), INTENT(IN) :: Cb
   INTEGER, INTENT(IN) :: Nb
   CHARACTER(*), INTENT(IN) :: Cc
   INTEGER, INTENT(IN) :: Nc
   CHARACTER(*), INTENT(IN) :: Cd
   INTEGER, INTENT(IN) :: Nd
   CHARACTER(*), INTENT(IN) :: Ce
   INTEGER, INTENT(IN) :: Ne
   CHARACTER(*), INTENT(IN) :: Cf
   INTEGER, INTENT(IN) :: Nf
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   !
   ! Local variable declarations
   !
   CHARACTER(32), DIMENSION(6) :: cpart
   INTEGER :: i
   INTEGER, DIMENSION(6) :: ilen
   EXTERNAL zpath
   !
   ! End of declarations
   !

   !     FORM PATH NAME (Obsolete)

   !     Subroutine ZPATH should be called instead of this routine

   !         This subroutine takes as input the six pathname parts and
   !     their respective lengths and gives as output the formed pathname
   !     and its length.  The pathname length gives the maximum length
   !     of the part (i.e., dimension).  Leading and trailing blanks
   !     are automatically removed.

   !       Input: CA, CB, CC, CD, CE, CF (--- Pathname parts)
   !              NA, NB, NC, ND, NE, NF (--- Pathname part lengths)

   !       Output: CPATH (--- Pathname)
   !               NPATH (--- Pathname length)

   cpart(1) = Ca
   cpart(2) = Cb
   cpart(3) = Cc
   cpart(4) = Cd
   cpart(5) = Ce
   cpart(6) = Cf

   ilen(1) = Na
   ilen(2) = Nb
   ilen(3) = Nc
   ilen(4) = Nd
   ilen(5) = Ne
   ilen(6) = Nf

   DO i = 1, 6
      IF (ilen(i) > 32) THEN
         ilen(i) = 32
      ELSE IF (ilen(i) <= 0) THEN
         ilen(i) = 1
         cpart(i) = " "
      END IF
   END DO

   CALL zpath(cpart(1)(1:ilen(1)), cpart(2)(1:ilen(2)), cpart(3)(1:ilen(3)), cpart(4)(1:ilen(4)), &
         & cpart(5)(1:ilen(5)), cpart(6)(1:ilen(6)), Cpath, Npath)

END SUBROUTINE zfpn
