SUBROUTINE zpath(Ca, Cb, Cc, Cd, Ce, Cf, Cpath, Npath)

   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Ca
   CHARACTER(*) :: Cb
   CHARACTER(*) :: Cc
   CHARACTER(*) :: Cd
   CHARACTER(*) :: Ce
   CHARACTER(*) :: Cf
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(OUT) :: Npath
   !
   ! Local variable declarations
   !
   CHARACTER(32), DIMENSION(6) :: cpart
   INTEGER :: i, ilen, j, jlen
   INTEGER, DIMENSION(6) :: ibeg, iend
   EXTERNAL chrflb
   !
   ! End of declarations
   !

   !     ZPATH forms a pathname from the input pathname parts.
   !     Pathnames longer than 80 characters are truncated before
   !     being returned but always contain the necessary seven forward
   !     slashes

   !     CA, CB, CC, CD, CE, CF - Input character strings
   !     CPATH -     Pathname character string returned
   !     NPATH -     Length of pathname string, also used as an indexer

   !     Written by John Miwa at HEC, 1988.

   !     Declare variables

   !     Fill pathname string with blanks
   Cpath = " "

   !     Get the beginning and ending positions of each pathname part
   CALL chrflb(Ca, ibeg(1), iend(1))
   CALL chrflb(Cb, ibeg(2), iend(2))
   CALL chrflb(Cc, ibeg(3), iend(3))
   CALL chrflb(Cd, ibeg(4), iend(4))
   CALL chrflb(Ce, ibeg(5), iend(5))
   CALL chrflb(Cf, ibeg(6), iend(6))

   !     Fill dummy character array
   cpart(1) = Ca
   cpart(2) = Cb
   cpart(3) = Cc
   cpart(4) = Cd
   cpart(5) = Ce
   cpart(6) = Cf

   Npath = 1
   DO i = 1, 6

      !     Calculate string lengths
      IF (iend(i) == 0) THEN
         ilen = 0
      ELSE
         ilen = iend(i) - ibeg(i) + 1
      END IF

      !     Place Slash in path
      Cpath(Npath:Npath) = "/"

      IF ((Npath + ilen) < 80) THEN

         !     Add pathname part to pathname
         IF (ilen/=0) Cpath(Npath + 1:) = cpart(i)(ibeg(i):iend(i))

         !     Compute new pathname length
         Npath = Npath + ilen + 1

      ELSE

         !     Add last part of pathname
         jlen = len(Cpath)
         IF (jlen > 80) jlen = 80
         Cpath(Npath + 1:jlen) = cpart(i)(ibeg(i):)
         !     Add ending slashmarks
         DO j = 1, 7 - i
            Cpath(jlen:jlen) = "/"
            jlen = jlen - 1
         END DO
         Npath = 80
         RETURN
      END IF

   END DO

   !     Add final slashmark
   Cpath(Npath:Npath) = "/"

END SUBROUTINE zpath
