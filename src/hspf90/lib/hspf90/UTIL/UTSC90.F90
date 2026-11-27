!

SUBROUTINE getkey(Group, Code)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     assign function code to each key interrupt

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: Group
   INTEGER, INTENT(OUT) :: Code

   !  + + + ARGUMENT DEFINITIONS + + +
   !     GROUP  - key group number:
   !              =0 for failure
   !              =1 printable character
   !              =2 unprintable keys
   !              =3 arrow keys
   !                 CODE=1,2,3,4 for UP,DOWN,RIGHT,LEFT
   !                      5 - home
   !                      6 - end
   !                      7 - page up
   !                      8 - page down
   !                     10 - insert
   !              =4 function keys
   !     CODE   - ASCII code or function key number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(1) :: achar
   INTEGER :: arrow, crflg, escape, f10flg, ichr, key, keypad

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Group = 0
   Code = 0

   escape = 27
   arrow = 91
   keypad = 79

   100 CALL qchr(achar, ichr)
   IF (ichr == 13) THEN
      !         carriage return typed
      crflg = 1
   ELSE
      !         something else
      crflg = 0
   END IF
   key = ichar(achar(1))
   key = mod(key, 128)
   IF (key/=escape) THEN
      IF (key < 32 .OR. key > 126) THEN
         Group = 2
         IF (key == 10) key = 13
      ELSE IF (key == 32 .AND. crflg == 1) THEN
         Group = 2
         key = 13
      ELSE
         Group = 1
      END IF

      Code = key
      RETURN
   END IF
   Loop_1_1: DO

      !       check second char of an escape sequence

      CALL qchr(achar, ichr)
      key = ichar(achar(1))
      key = mod(key, 128)
      IF (key/=escape) THEN

         !       check for arrow key

         IF (key/=arrow) THEN

            !       check for keypad interrupt

            IF (key/=keypad) GOTO 100

            CALL qchr(achar, ichr)
            key = ichar(achar(1))
            key = mod(key, 128)
            IF (key/=escape) THEN
               IF (key > 111 .AND. key < 122) THEN
                  key = key - 112
               ELSE IF (key > 107 .AND. key < 111) THEN
                  key = key - 97
               ELSE IF (key > 79 .AND. key < 84) THEN
                  key = key - 79
               ELSE IF (key == 77) THEN
                  key = 10
               END IF
               Group = 4
               Code = key
               EXIT Loop_1_1
            END IF
         ELSE
            CALL qchr(achar, ichr)
            key = ichar(achar(1))
            key = mod(key, 128)
            IF (key/=escape) THEN
               IF (key > 64 .AND. key < 69) THEN
                  !         arrow key
                  Group = 3
                  key = key - 64
                  Code = key
                  EXIT Loop_1_1
               ELSE IF (key == 53) THEN
                  !         page up
                  Group = 3
                  Code = 7
                  CALL qchr(achar, ichr)
               ELSE IF (key == 54) THEN
                  !         page down
                  Group = 3
                  Code = 8
                  CALL qchr(achar, ichr)
               ELSE IF (key == 72) THEN
                  !         home
                  Group = 3
                  Code = 5
               ELSE IF (key == 49 .OR. key == 50) THEN
                  !         function key? might be, check next key
                  IF (key == 49) THEN
                     !           function keys 1 - 8
                     f10flg = 0
                  ELSE
                     !           function keys 9 - 12
                     f10flg = 1
                  END IF
                  CALL qchr(achar, ichr)
                  key = ichar(achar(1))
                  key = mod(key, 128)
                  IF (f10flg == 0) THEN
                     !           which function key, 1 - 8?
                     IF (key == 49) THEN
                        !             f1
                        Group = 4
                        Code = 1
                     ELSE IF (key == 50) THEN
                        !             f2
                        Group = 4
                        Code = 2
                     ELSE IF (key == 51) THEN
                        !             f3
                        Group = 4
                        Code = 3
                     ELSE IF (key == 52) THEN
                        !             f4
                        Group = 4
                        Code = 4
                     ELSE IF (key == 53) THEN
                        !             f5
                        Group = 4
                        Code = 5
                     ELSE IF (key == 55) THEN
                        !             f6
                        Group = 4
                        Code = 6
                     ELSE IF (key == 56) THEN
                        !             f7
                        Group = 4
                        Code = 7
                     ELSE IF (key == 57) THEN
                        !             f8
                        Group = 4
                        Code = 8
                     END IF
                     !           which function key, 9 - 12?
                  ELSE IF (key == 48) THEN
                     !             f9
                     Group = 4
                     Code = 9
                  ELSE IF (key == 49) THEN
                     !             f10
                     Group = 4
                     Code = 10
                  ELSE IF (key == 51) THEN
                     !             f11
                     Group = 4
                     Code = 11
                  ELSE IF (key == 52) THEN
                     !             f12
                     Group = 4
                     Code = 12
                  END IF
                  !           strip off trailing character
                  IF (Group == 4) CALL qchr(achar, ichr)
               END IF
               IF (Group/=0) EXIT Loop_1_1
            END IF
         END IF
      END IF
   END DO Loop_1_1
   !     WRITE (*,*) 'GROUP,CODE ',GROUP,CODE

END SUBROUTINE getkey


SUBROUTINE scprbn(Len, Rmflg, Crflg, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     prints a string to the terminal with no cr/lf

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Rmflg
   INTEGER, INTENT(IN) :: Crflg
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - len of string to write (characters)
   !     RMFLG  - relative movement flag
   !     CRFLG  - carriage return flag 0
   !              0 - no
   !              1 - yes
   !     STR    - characters to write

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   CHARACTER(max(1, Len)) :: lbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Len
      lbuf(i:i) = Str(i)
   END DO

   IF (Len > 0) WRITE(*, "(A)", ADVANCE="NO") lbuf(1:Len)
   IF (Crflg == 1) WRITE(*, "(A)") ""

END SUBROUTINE scprbn


SUBROUTINE c1in(I2char)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Return the next character from line-buffered standard input.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT16), INTENT(OUT) :: I2char

   !  + + + ARGUMENT DEFINITIONS + + +
   !     I2CHAR - integer*2 equivalent of keyboard response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   LOGICAL, SAVE :: end_of_line_pending
   INTEGER, SAVE :: input_len, input_pos, input_status
   CHARACTER(256), SAVE :: input_line

   !  + + + LOCAL VARIABLES + + +
   DATA input_len, input_pos, input_status, end_of_line_pending/0, 1, 0, .FALSE./

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (input_pos > input_len .AND. .NOT.end_of_line_pending) THEN
      READ(*, "(A)", IOSTAT=input_status) input_line
      IF (input_status/=0) THEN
         I2char = 0
         RETURN
      END IF
      input_len = len_trim(input_line)
      input_pos = 1
      end_of_line_pending = .TRUE.
   END IF

   IF (input_pos <= input_len) THEN
      I2char = INT(ichar(input_line(input_pos:input_pos)), KIND=KIND(I2char))
      input_pos = input_pos + 1
   ELSE
      I2char = 10
      end_of_line_pending = .FALSE.
   END IF

END SUBROUTINE c1in


SUBROUTINE c1int(I2char)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Standard Fortran input cannot poll without waiting; read the next
   !     line-buffered character just as c1in does.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT16), INTENT(OUT) :: I2char

   !  + + + ARGUMENT DEFINITIONS + + +
   !     I2CHAR - integer*2 equivalent of keyboard response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL c1in

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL c1in(I2char)

END SUBROUTINE c1int
