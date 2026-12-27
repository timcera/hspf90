SUBROUTINE zchkpn(Cpath, Npath, Istat)
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(OUT) :: Cpath
   INTEGER, INTENT(IN) :: Npath
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ii, mascii, nsl, null
   !
   ! End of declarations
   !

   !     Check to see that the pathname provided meets certain specs

   !     Written by Bob Carl

   !     Input Arguments:

   !       CPATH  = The DSS pathname (/A/B/C/D/E/F/).  Must be of type
   !                character.
   !       NPATH  = The number of characters in the pathname CPATH.

   !     Output Arguments

   !       ISTAT  = The status parameter returned to indicate the validity
   !                of the pathname.  Possible status codes are:

   !                  ISTAT      Description

   !                   +6        Null character(s) set to blank.

   !                    0        Pathname is valid.

   !                   -1        First character in pathname is not a slash
   !                             ("/").

   !                   -2        Last character in pathname is not a slash
   !                             ("/").

   !                   -3        The number of slashes ("/") is not seven -
   !                             there must be exactly seven slashes.

   !                   -4        There are fewer than seven characters in
   !                             the pathname.

   !                   -5        There are more than eighty characters in
   !                             the pathname.

   !                   -6        Bad character(s) in pathname.

   !     - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -

   !ADD C.ZDSSMZ

   Istat = 0
   null = 0

   !     CORRECT RANGE FOR NUMBER OF CHARACTERS?
   IF (Npath > 6 .AND. Npath < 81) THEN

      !     FIRST CHARACTER MUST BE SLASH
      IF (Cpath(1:1)/="/") THEN
         Istat = -1
         GOTO 200

         !     LAST CHARACTER MUST BE SLASH
      ELSE IF (Cpath(Npath:Npath)/="/") THEN
         Istat = -2
         GOTO 200

         !     CHECK EACH CHARACTER IN PATHNAME
      ELSE
         nsl = 0
         DO i = 1, Npath
            ii = i

            mascii = ichar(Cpath(i:i))

            !     COUNT THE NUMBER OF SLASHES
            IF (mascii == 47) THEN
               nsl = nsl + 1

               !     CHANGE NULL (0) TO BLANK (32)
            ELSE IF (mascii == 0) THEN
               Istat = 6
               Cpath(i:i) = " "
               null = null + 1
            ELSE IF (mascii < 32) THEN
               Istat = -6
               GOTO 200
            ELSE IF (mascii > 126) THEN
               Istat = -6
               GOTO 200
            END IF

         END DO

         IF (nsl/=7) THEN
            Istat = -3
            GOTO 200
         END IF
      END IF

      !     TOO FEW CHARACTERS IN PATHNAME
   ELSE IF (Npath < 7) THEN
      Istat = -4
      GOTO 200

      !     TOO MANY CHARACTERS IN PATHNAME
      !     - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
   ELSE IF (Npath > 80) THEN
      Istat = -5
      GOTO 200
   END IF

   100 RETURN

   200 IF (MLevel > 2) THEN

      WRITE(MUnit, 99001) Istat
      99001 FORMAT(" Invalid Pathname Given;  Status:", i4)

      IF (Istat == -1) THEN
         WRITE(MUnit, 99002) Cpath(1:Npath)
         99002 FORMAT(" Pathname does not begin with a slash:", /, 1X, a)

      ELSE IF (Istat == -2) THEN
         WRITE(MUnit, 99003) Cpath(1:Npath)
         99003 FORMAT(" Pathname does not end with a slash:", /, 1X, a)

      ELSE IF (Istat == -3) THEN
         WRITE(MUnit, 99004) Cpath(1:Npath)
         99004 FORMAT(" The pathname does not contain 7 slashes:", /, 1X, a)

      ELSE IF (Istat == -4) THEN
         WRITE(MUnit, 99005) Npath
         99005 FORMAT(" The pathname contains less than 7 characters;  Length:", i5)
         IF (Npath > 0) WRITE(MUnit, 99006) Cpath(1:Npath)

      ELSE IF (Istat == -5) THEN
         WRITE(MUnit, 99007) Npath
         99007 FORMAT(" The pathname contains more than 80 characters;  ", "Length:", i7)
         WRITE(MUnit, 99006) Cpath(1:min(160, Npath))

      ELSE IF (Istat == -6) THEN
         i = ichar(Cpath(ii:ii))
         WRITE(MUnit, 99008) ii
         99008 FORMAT(" The pathname contains an invalid character:", /, " Decimal Value:", i4, &
               ",  position:", i3)
         WRITE(MUnit, 99006) Cpath(1:80)

      ELSE IF (Istat == +6 .AND. MLevel > 3) THEN
         WRITE(MUnit, 99009) null
         99009 FORMAT(" Caution:", i4, " Characters in the pathname were ", &
               "converted from null to blank characters.")

      END IF
   END IF
   GOTO 100
   99006 FORMAT(1X, a)

END SUBROUTINE zchkpn
