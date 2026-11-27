SUBROUTINE xosvar(wdname, filnam)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  check for operating system variable.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(256), INTENT(IN) :: wdname
   CHARACTER(256), INTENT(OUT) :: filnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDNAME - name of the WDM file
   !  FILNAM - output name from operating system

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL get_hspf_msg_file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL get_hspf_msg_file(wdname)
   !     no environment variable set, try wdname
   IF (len_trim(filnam) == 0) filnam = wdname

END SUBROUTINE xosvar


SUBROUTINE xgtarg(fname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get name of input file from command line
   !  *** Lahey specific ***

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(64), INTENT(INOUT) :: fname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNAME  - Name of input file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: tname

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL get_command_argument(1, tname)
   WRITE(99, *) "XGTARG1:", fname
   WRITE(99, *) "      2:", tname

   IF (tname == " ") THEN
      !     prompt user
      WRITE(*, 99002)

      !  + + + OUTPUT FORMATS + + +
      99002 FORMAT(//, " Enter the name of your input file: ")
      READ(*, 99001) tname

      !  + + + INPUT FORMATS + + +
      99001 FORMAT(a64)
   END IF

   !     use user-supplied file name
   IF (tname/=" ") fname = tname

END SUBROUTINE xgtarg


SUBROUTINE xgtchr(ch1, ch2, ch3)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get characters for screen display
   !  pc specific

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), INTENT(OUT) :: ch1
   CHARACTER(1), INTENT(OUT) :: ch2
   CHARACTER(1), INTENT(OUT) :: ch3

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CH1    - character for hspf screen output
   !  CH2    - character for hspf screen output
   !  CH3    - character for hspf screen output

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ch1 = char(176)
   ch2 = char(219)
   ch3 = char(205)

END SUBROUTINE xgtchr


SUBROUTINE xclrsc
   IMPLICIT NONE(TYPE, EXTERNAL)
   !  + + + END SPECIFICATIONS + + +
   WRITE(*, 99001)

   !  + + + PURPOSE + + +
   !  clear screen for hspf run
   !  pc specific

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(1X, "[2J")

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE xclrsc


SUBROUTINE xgtrcl(base, rcl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get record length
   !  pc specific

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: base
   INTEGER, INTENT(OUT) :: rcl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  BASE - base number of record length
   !  RCL  - total record length

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rcl = 4 * base

END SUBROUTINE xgtrcl


SUBROUTINE xplfrm(frm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get frm for pltgen

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(30), INTENT(OUT) :: frm

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FRM    - format needed for pltgen

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   frm = "FORMATTED"

END SUBROUTINE xplfrm
