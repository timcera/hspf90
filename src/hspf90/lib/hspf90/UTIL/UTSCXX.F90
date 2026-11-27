!

SUBROUTINE qchr(Chr, Ichr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     gets a single character from a terminal

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), INTENT(OUT) :: Chr
   INTEGER, INTENT(OUT) :: Ichr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CHR    - character typed at terminal
   !     ICHR   - ASCII integer code for character

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT16) :: i2char

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL c1in

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL c1in(i2char)
   Ichr = i2char
   !     get rid of extra bits
   Ichr = mod(Ichr, 128)
   IF (Ichr == 10) Ichr = 13
   Chr = char(Ichr)

END SUBROUTINE qchr


SUBROUTINE sccuhm(Crow, Ccol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     moves the cursor home (1,1)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: Crow
   INTEGER, INTENT(OUT) :: Ccol

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CROW   - cursor ending row=1
   !     CCOL   - cursor ending column=1

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Crow = 1
   Ccol = 1

   CALL sccumv(Crow, Ccol)

END SUBROUTINE sccuhm


SUBROUTINE scprst(Len, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     prints a string to the terminal with no cr/lf

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(256) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - length of string to write (characters)
   !     STR    - characters to write

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: crflg, rmflg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL scprbf

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   crflg = 0
   rmflg = 0
   CALL scprbf(Len, rmflg, crflg, Str)

END SUBROUTINE scprst


SUBROUTINE scprbf(Len, Rmflg, Crflg, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     builds an output string buffer and writes it out

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(INOUT) :: Rmflg
   INTEGER, INTENT(IN) :: Crflg
   CHARACTER(1), INTENT(IN), DIMENSION(*) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(255), SAVE :: obuff
   INTEGER, SAVE :: strpos

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: ctmp
   INTEGER :: i, lcrflg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA strpos/0/

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, scprbn

   !     + + + ARGUMENTS DEFINITIONS + + +
   !     LEN    - length of string to write
   !     RMFLG  - relative movement flag 0-check, 1-yes
   !     CRFLG  - carriage return/line feed flag, 0-dont,
   !              0 - don't
   !              1 - do always
   !              2 - do if something in buffer
   !     STR    - string to write(or store in buffer)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Len > 0) THEN
      !       save the new characters
      CALL copyc(Len, Str, obuff(strpos + 1))
      strpos = strpos + Len
   END IF
   IF (strpos > 0 .AND. Crflg/=0 .AND. Rmflg == 0) THEN
      !       look for relative cursor movement
      i = 0
      Loop_1_1: DO
         i = i + 1
         IF (ichar(obuff(i)) == 27) THEN
            !           found esc
            i = i + 4
            IF (i <= Len) THEN
               ctmp = obuff(i)
               !               start from where we are
               IF (ctmp == "A" .OR. ctmp == "B" .OR. ctmp == "C" .OR. ctmp == "D") Rmflg = 1
            END IF
         END IF
         IF (i >= Len) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF ((Crflg == 2 .AND. strpos > 0) .OR. strpos > 128) THEN
      !       time to write out the string before a character input or color change
      lcrflg = 0
      CALL scprbn(strpos, Rmflg, lcrflg, obuff)
      strpos = 0
   ELSE IF (Crflg == 1) THEN
      !       time to write out the string
      IF (strpos == 0) THEN
         !         just need a cr/lf
         WRITE(*, 99001)

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(a1)
      ELSE
         lcrflg = 1
         CALL scprbn(strpos, Rmflg, lcrflg, obuff)
      END IF
      strpos = 0
   END IF

END SUBROUTINE scprbf


SUBROUTINE colset(For, Bac)
   USE hspf_screen_color_state, ONLY: &
         fore, &
         back
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     routine to set the foreground and background colors

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: For
   INTEGER, INTENT(IN) :: Bac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FOR    - color to set foreground to
   !     BAC    - color to set background to

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: crflg, len, rmflg
   CHARACTER(1), DIMENSION(255) :: str

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL scprbf

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     force write of anything in buffer with old color
   len = 0
   rmflg = 2
   crflg = 2
   str(1) = " "
   CALL scprbf(len, rmflg, crflg, str)

   !     change the colors
   FOre = For
   BAck = Bac

END SUBROUTINE colset


SUBROUTINE colget(For, Bac)
   USE hspf_screen_color_state, ONLY: &
         fore, &
         back
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: For
   INTEGER, INTENT(OUT) :: Bac
   !
   ! End of declarations
   !

   !     routine to return the current values of the fore- and background

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FOR    - current foreground color
   !     BAC    - current background color

   !     + + + COMMON BLOCK + + +

   For = FOre
   Bac = BAck

END SUBROUTINE colget


SUBROUTINE zbeep
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     ring terminal bell

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: bell

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zfmtwr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   bell = char(7)
   CALL zfmtwr(bell)

END SUBROUTINE zbeep


SUBROUTINE zfmtwr(String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     write string using a language-dependent format statement

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STRING - character string to write

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, i2
   CHARACTER(255) :: lstr
   CHARACTER(1), DIMENSION(255) :: lstr1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(lstr1, lstr)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL scprbf

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   lstr = String
   CALL scprbf(len(String), i1, i2, lstr1)

END SUBROUTINE zfmtwr


SUBROUTINE zwrscr(String, Line, Column)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     write a string to specific screen position

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: String
   INTEGER, INTENT(IN) :: Line
   INTEGER, INTENT(IN) :: Column

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STRING - character string to write
   !     LINE   - starting line number to write
   !     COLUMN - starting column number to write

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, zfmtwr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL sccumv(Line, Column)
   CALL zfmtwr(String(1:len(String)))

END SUBROUTINE zwrscr
