!

SUBROUTINE cmftab(Messfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   !
   ! Local variable declarations
   !
   INTEGER :: resp, sclu, sgrp
   EXTERNAL cretab, modtab, qresp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This utility creates FTABLEs or modifies the
   !     FTABLEs of an HSPF uci file.

   !     To create an FTABLE you need two files, one with a set of rating
   !     curves and another with specifications for each FTABLE to be
   !     created.

   !     To modify an FTABLE you may enter a multiplier for each
   !     of the first four columns.  The input file is read, FTABLE
   !     columns modified, and an output file is written.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 57

   100 sgrp = 101
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         create new ftables
      CALL cretab(Messfl, sclu)

      !         return one level up
      GOTO 200
   CASE (3)
      GOTO 200
   END SELECT

   !         modify tables
   CALL modtab(Messfl, sclu)

   200 IF (resp/=3) GOTO 100

END SUBROUTINE cmftab


SUBROUTINE modtab(Messfl, Sclu)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   !
   ! Local variable declarations
   !
   REAL :: a, am, e, em, v, vm
   CHARACTER(80) :: crec
   INTEGER :: done, fnum, found, i, i0, i1, i2, i4, i8, iret, ncol, numf, sgrp
   INTEGER, DIMENSION(2) :: ifile
   INTEGER, DIMENSION(1) :: ival
   REAL, DIMENSION(5) :: q, qm
   REAL, DIMENSION(8) :: rval
   EXTERNAL prntxt, q1edit, q1init, qgetf, qgetr, qseti, qsetr, zgtret, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE  + + +
   !     For each FTABLE to be modified you must enter a multiplier
   !     for each of the columns. Input must be FTABLE format used
   !     for an HSPF UCI input file. The input file is read, FTABLE
   !     columns modified, and an output file is written. All non-
   !     FTABLE lines and comment lines in the UCI file will be
   !     copied to the output file. This program assumes that there
   !     is one comment line in the FTABLE block before the record
   !     with the number of rows and number of columns and two
   !     comment line before the actual records for the FTABLE.
   !     This program will ask you for the name of the input and
   !     output files and the multipliers to be used.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i4 = 4
   i8 = 8
   em = 1.0
   am = 1.0
   vm = 1.0
   qm(1) = 1.0
   qm(2) = 1.0
   qm(3) = 1.0
   qm(4) = 1.0
   qm(5) = 1.0

   !     allow 'Prev' command
   CALL zstcma(i4, i1)
   !     give preliminary message
   sgrp = 102
   CALL prntxt(Messfl, Sclu, sgrp)
   CALL zgtret(iret)
   !     turn off 'Prev' command
   CALL zstcma(i4, i0)
   IF (iret == 1) THEN
      !       user wants to continue
      !       allow 'Prev' command
      CALL zstcma(i4, i1)
      !       enter file names
      sgrp = 103
      CALL q1init(Messfl, Sclu, sgrp)
      CALL q1edit(iret)
      !       turn off 'Prev' command
      CALL zstcma(i4, i0)
      IF (iret == 1) THEN
         !         user wants to continue
         CALL qgetf(i2, ifile)

         found = 0
         DO
            READ(ifile(1), FMT="(A80)", END=40, ERR=20) crec
            IF (crec(3:8) == "FTABLE") THEN
               !             start of ftable
               found = 1
               READ(crec, FMT="(12X,I3)", END=40, ERR=20) fnum

               !             Program assumes that there is one comment line
               !             in the FTABLE block before the record with the
               !             number of rows and number of columns and two
               !             comment line before the actual records for the FTABLE.
               WRITE(ifile(2), FMT = "(A80)") crec
               READ(ifile(1), FMT="(A80)", END=40, ERR=20) crec
               WRITE(ifile(2), FMT = "(A80)") crec
               READ(ifile(1), FMT="(A80)", END=40, ERR=20) crec
               WRITE(ifile(2), FMT = "(A80)") crec
               READ(crec, FMT="(5X,I5)", ERR=20) ncol
               READ(ifile(1), FMT="(A80)", END=40, ERR=20) crec
               WRITE(ifile(2), FMT = "(A80)") crec
               READ(ifile(1), FMT="(A80)", END=40, ERR=20) crec
               WRITE(ifile(2), FMT = "(A80)") crec
               READ(ifile(1), FMT="(A80)", END=40, ERR=20) crec

               !             do screen to enter multipliers
               sgrp = 104
               CALL q1init(Messfl, Sclu, sgrp)
               ival(1) = fnum
               CALL qseti(i1, ival)
               rval(1) = em
               rval(2) = am
               rval(3) = vm
               rval(4) = qm(1)
               rval(5) = qm(2)
               rval(6) = qm(3)
               rval(7) = qm(4)
               rval(8) = qm(5)
               CALL qsetr(i8, rval)
               CALL q1edit(iret)
               IF (iret == 1) THEN
                  !               user wants to continue
                  CALL qgetr(i8, rval)
                  em = rval(1)
                  am = rval(2)
                  vm = rval(3)
                  qm(1) = rval(4)
                  qm(2) = rval(5)
                  qm(3) = rval(6)
                  qm(4) = rval(7)
                  qm(5) = rval(8)
               END IF
               Loop_2_1: DO

                  IF (crec(3:5)/="END") THEN
                     !                 not end, so process
                     !                 WRITE(*,FMT='(A)') CREC
                     !                 determine number of discharge fields on ftable
                     numf = ncol - 3
                     IF (numf < 1) numf = 1

                     READ(crec, FMT="(8F10.1)", END=20, ERR=20) e, a, v, (q(i), i = 1, numf)
                     e = e * em
                     a = a * am
                     v = v * vm
                     DO i = 1, numf
                        q(i) = q(i) * qm(i)
                     END DO
                     WRITE(ifile(2), FMT = "(F10.3,F10.3,F10.2,5F10.2)") e, a, v, (q(i), i = 1, &
                           numf)
                     done = 0
                     READ(ifile(1), FMT="(A80)", END=40, ERR=20) crec
                  ELSE
                     done = 1
                     WRITE(ifile(2), FMT = "(A80)") crec
                  END IF
                  IF (done/=0) EXIT Loop_2_1
               END DO Loop_2_1
            ELSE
               WRITE(ifile(2), FMT = "(A80)") crec
            END IF
         END DO

         !           problem reading input file
         20 sgrp = 105
         CALL prntxt(Messfl, Sclu, sgrp)
         40 IF (found == 0) THEN
            !           no ftables found in this file
            sgrp = 113
            CALL prntxt(Messfl, Sclu, sgrp)
         END IF
         CLOSE(UNIT = ifile(1))
         CLOSE(UNIT = ifile(2))

      END IF
   END IF

END SUBROUTINE modtab


SUBROUTINE cretab(Messfl, Sclu)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXRCH = 200
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(MAXRCH) :: cumda, length
   INTEGER :: fin1, fin2, fout, i0, i1, i3, i4, iret, n, numrch, sgrp
   INTEGER, DIMENSION(3) :: ifile
   INTEGER, DIMENSION(1) :: ival
   CHARACTER(80) :: line
   INTEGER, DIMENSION(MAXRCH) :: tabno
   EXTERNAL compft, pmxtxi, prntxt, q1edit, q1init, qgetf, zgtret, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     To create an FTABLE you need two files, one with a set of
   !     rating curves and another with specifications for each FTABLE
   !     to be created.  Comment lines can be included anywhere
   !     in the file by placing a 'C' or '#' in the first column.

   !     The rating curve file must have a record with an 'R' in
   !     column 1(first byte) followed by the drainage area in square
   !     miles in the next 9 columns. Following the 'R' record are
   !     records for the rating table with stage(elevation)(ft), top
   !     width of flow(ft), cross-sectional area of flow(sqft), and
   !     discharge(cuft/sec). All records must have increasing value
   !     for the numbers entered. The program can accept up to 100
   !     rating curves. Ratings can have up to 25 rows, but remember
   !     the number of rows times number of columns in an FTABLE
   !     cannot exceed 100.

   !     The reach specifications file must contain a record for each
   !     reach that needs to be computed (each FTABLE to be created).
   !     Each record must contain the following fields: FTABLE
   !     number(integer), length of the reach(mi), and total
   !     contributing drainage area(sqmi). The program can accept
   !     up to 200 reaches.

   !     The program matches each reach in the reach specifications file
   !     with a rating curve that has the closest drainage area. The
   !     stage and discharge are used directly and the top width and
   !     and cross-sectional area values in the rating are multiplied
   !     by the reach length and converted to acres and acre-feet,
   !     respectively.

   !     Both files use a free field format so values must be separated
   !     by at least one blank (use space bar).

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4

   !     allow 'Prev' command
   CALL zstcma(i4, i1)
   !     give preliminary message
   sgrp = 106
   CALL prntxt(Messfl, Sclu, sgrp)
   CALL zgtret(iret)
   !     turn off 'Prev' command
   CALL zstcma(i4, i0)
   IF (iret == 1) THEN
      !       user wants to continue
      !       allow 'Prev' command
      CALL zstcma(i4, i1)
      !       enter file names
      sgrp = 107
      CALL q1init(Messfl, Sclu, sgrp)
      CALL q1edit(iret)
      !       turn off 'Prev' command
      CALL zstcma(i4, i0)
      IF (iret == 1) THEN
         !         user wants to continue
         CALL qgetf(i3, ifile)
         !         get name of files and open the files
         fin1 = ifile(1)
         fin2 = ifile(2)
         fout = ifile(3)

         !         read the file with reach numbers and characteristics
         n = 0
         DO
            READ(fin2, FMT="(A)", END=40) line
            !           write(*,*) line
            IF (line(1:1)/="c" .AND. line(1:1)/="C" .AND. line(1:1)/="#") THEN
               !             comment line, ignore
               !             process record
               n = n + 1
               READ(line, *, ERR=20) tabno(n), length(n), cumda(n)
            END IF
            IF (n >= 100) GOTO 40
         END DO
         !           bad record, use up to that point
         20 sgrp = 109
         ival(1) = n
         CALL pmxtxi(Messfl, Sclu, sgrp, i4, i1, i0, i1, ival)
         n = n - 1
         !         close file with reach specifications
         40 CLOSE(fin2)
         numrch = n

         !         call routine to compute ftables
         CALL compft(Messfl, Sclu, i1, fin1, fout, MAXRCH, numrch, tabno, length, cumda)

         !         close output file
         CLOSE(fout)
      END IF
   END IF

END SUBROUTINE cretab


SUBROUTINE compft(Messfl, Sclu, Intact, Fin1, Fout, Maxrch, Numrch, Tabno, Length, Cumda)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXRAT = 100, MAXROW = 25
   !
   ! Dummy argument declarations
   !
   INTEGER :: Maxrch
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Intact
   INTEGER :: Fin1
   INTEGER :: Fout
   INTEGER :: Numrch
   INTEGER, DIMENSION(Maxrch) :: Tabno
   REAL, DIMENSION(Maxrch) :: Length
   REAL, DIMENSION(Maxrch) :: Cumda
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(MAXRAT) :: area
   INTEGER :: i1, numrat, sgrp
   INTEGER, DIMENSION(1) :: ival
   INTEGER, DIMENSION(MAXRAT) :: numrow
   REAL, DIMENSION(MAXRAT, MAXROW, 4) :: rat
   EXTERNAL getrat, pmxtxi, prntxt, wrftab
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do computations to produce ftables, with interaction

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     INTACT - interactive version flag
   !     FIN1   - input file unit number
   !     FOUT   - output file unit number, or record number if batch version
   !     MAXRCH - max number of reaches
   !     NUMRCH - actual number of reaches
   !     TABNO  - array of ftable numbers
   !     LENGTH - array of reach lengths
   !     CUMDA  - array of upstream areas for each reach

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   !     read the file with the ratings
   CALL getrat(Fin1, MAXRAT, MAXROW, rat, numrat, area, numrow)
   !     close file with ratings
   CLOSE(Fin1)
   IF (numrat >= 0) THEN

      !       give message with number of curves read
      IF (Intact == 1) THEN
         sgrp = 108
         ival(1) = numrat
         CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i1, i1, ival)
      END IF

      IF (Numrch > 0) THEN
         !         give message for number of reaches read
         IF (Intact == 1) THEN
            sgrp = 110
            ival(1) = Numrch
            CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i1, i1, ival)
         END IF

         CALL wrftab(Maxrch, MAXRAT, MAXROW, Cumda, area, numrat, Intact, Fout, Tabno, numrow, &
               & Numrch, Length, rat)

      ELSE IF (Intact == 1) THEN
         !         send message that reach information not read successfully
         sgrp = 111
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
   ELSE IF (Intact == 1) THEN
      !       send message that no rating curves read successfully
      sgrp = 112
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE compft
