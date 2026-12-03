! SUBROUTINE arrinp was moved from '../UTMISC.F90'
SUBROUTINE arrinp(Messfl, Group, Nval, Obuff)
   USE hspf_terminal_file_state, ONLY: terifl, &
         logfl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine gets a set of real numbers from the user from the
   !  terminal.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Group
   INTEGER, INTENT(IN) :: Nval
   REAL, INTENT(INOUT), DIMENSION(Nval) :: Obuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  GROUP  - group number in the message file
   !  NVAL   - number of values to get
   !  OBUFF  - array of the values

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bvflg, i, qnum

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL prntxt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   100 bvflg = 0
   !  fill array ( enter values seperated by commas or blanks.)
   qnum = 12
   CALL prntxt(Messfl, Group, qnum)
   READ(TErifl, *, ERR=200)(Obuff(i), i = 1, Nval)
   IF (LOgfl > 0) WRITE(LOgfl, *)(Obuff(i), i = 1, Nval)
   !  input complete.
   qnum = 14
   CALL prntxt(Messfl, Group, qnum)
   GOTO 300
   !  bad input value, try again from start.
   200 bvflg = 1
   qnum = 13
   CALL prntxt(Messfl, Group, qnum)
   300 IF (bvflg == 1) GOTO 100

END SUBROUTINE arrinp


! SUBROUTINE trminl was moved from '../UTMISC.F90'
SUBROUTINE trminl(Trmi, Temp, Log)
   USE hspf_terminal_file_state, ONLY: terifl, &
         tempfl, &
         logfl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine set Fortran unit numbers for the log file and the
   !  terminal.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Trmi
   INTEGER, INTENT(IN) :: Temp
   INTEGER, INTENT(IN) :: Log

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TRMI   - Fortran unit number for terminal input
   !  TEMP   - Fortran unit number of temporary file for terminal input
   !  LOG    - Fortran unit number of log file of user responses

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   TErifl = Trmi
   TEmpfl = Temp
   LOgfl = Log

END SUBROUTINE trminl
