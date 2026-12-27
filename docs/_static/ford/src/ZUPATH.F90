SUBROUTINE zupath(Cpath, Ibpart, Iepart, Ilpart, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(OUT), DIMENSION(6) :: Ibpart
   INTEGER, INTENT(OUT), DIMENSION(6) :: Iepart
   INTEGER, INTENT(OUT), DIMENSION(6) :: Ilpart
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ipsl, islash, j, k, npath
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !     This subroutine takes a pathname and determines the beginning
   !     and ending positions of each of the pathname parts.

   !     CPATH is the pathname character string.
   !     IBPART is an array returning the beginning position of each part.
   !     IEPART is an array returning the ending position of each part.
   !     ILPART is an array returning the length of each part.
   !     ISTAT is a parameter that is returned as -1 if an error
   !           is found in the pathname.

   !     Written by John Miwa at HEC, 1988.

   Istat = 0
   CALL chrlnb(Cpath, npath)

   DO i = 1, 6
      Ilpart(i) = 0
   END DO

   !     Look for the first slash [/] in the pathname
   ipsl = index(Cpath, "/")
   IF (ipsl == 0) THEN
      Istat = -1
      GOTO 100
   END IF

   DO i = 1, 6
      j = ipsl + 1
      IF (j > npath) GOTO 200
      k = index(Cpath(j:), "/")

      !     Set flag if the pathname contains an error (not enough slashes)
      IF (k == 0) GOTO 200

      islash = ipsl + k

      !     Compute the length, beginning, and ending positions
      Ilpart(i) = islash - ipsl - 1
      Ibpart(i) = ipsl + 1
      Iepart(i) = islash - 1
      IF (Ilpart(i) <= 0) Iepart(i) = Ibpart(i)

      !     Save the current slash position in the Previous Slash variable
      ipsl = islash
   END DO

   100 RETURN

   200 Istat = -1
   GOTO 100

END SUBROUTINE zupath
