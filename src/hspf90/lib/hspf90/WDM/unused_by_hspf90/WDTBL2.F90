SUBROUTINE wtbcdi(Nrows, Nindex, Index, Val, Tbrbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Nindex
   INTEGER, INTENT(IN) :: Index
   INTEGER, INTENT(IN), DIMENSION(Nrows) :: Val
   REAL, INTENT(OUT), DIMENSION(Nindex, Nrows) :: Tbrbuf
   !
   ! Local variable declarations
   !
   INTEGER :: row, temp
   REAL :: tempx
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  Place column of integer data into table buffer.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NROWS  - number of rows to be added to table buffer
   !  NINDEX - number of actual columns in table buffer
   !  INDEX  - actual column being added to table buffer
   !  VAL    - column of integer values to be added to table buffer
   !  TBRBUF - table buffer

   !  + + + LOCAL VARIABLES + + +

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tempx, temp)

   !  + + + END SPECIFICATIONS + + +

   row = 0
   Loop_1_1: DO
      !     move value for this row into buffer
      row = row + 1
      temp = Val(row)
      Tbrbuf(Index, row) = tempx
      IF (row >= Nrows) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wtbcdi


SUBROUTINE wtbcdr(Nrows, Nindex, Index, Val, Tbrbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Nindex
   INTEGER, INTENT(IN) :: Index
   REAL, INTENT(IN), DIMENSION(Nrows) :: Val
   REAL, INTENT(OUT), DIMENSION(Nindex, Nrows) :: Tbrbuf
   !
   ! Local variable declarations
   !
   INTEGER :: row
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  Place column of real data into table buffer.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NROWS  - number of rows to be added to table buffer
   !  NINDEX - number of actual columns in table buffer
   !  INDEX  - actual column being added to table buffer
   !  VAL    - column of real values to be added to table buffer
   !  TBRBUF - table buffer

   !  + + + LOCAL VARIABLES + + +

   !  + + + END SPECIFICATIONS + + +

   row = 0
   Loop_1_1: DO
      !     move value for this row into buffer
      row = row + 1
      Tbrbuf(Index, row) = Val(row)
      IF (row >= Nrows) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wtbcdr


SUBROUTINE wtbcdd(Nrows, Nindex, Index, Val, Tbrbuf)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Nindex
   INTEGER, INTENT(IN) :: Index
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Nrows) :: Val
   REAL, INTENT(OUT), DIMENSION(Nindex, Nrows) :: Tbrbuf
   !
   ! Local variable declarations
   !
   INTEGER :: indx2, row
   REAL(KIND=REAL64) :: temp
   REAL, DIMENSION(2) :: tempx
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  Place column of double precision data into table buffer.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NROWS  - number of rows to be added to table buffer
   !  NINDEX - number of actual columns in table buffer
   !  INDEX  - actual column being added to table buffer
   !  VAL    - column of double precision values to be added to table buffer
   !  TBRBUF - table buffer

   !  + + + LOCAL VARIABLES + + +

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tempx, temp)

   !  + + + END SPECIFICATIONS + + +

   row = 0
   indx2 = Index + 1
   Loop_1_1: DO
      !     move value for this row into buffer
      row = row + 1
      temp = Val(row)
      Tbrbuf(Index, row) = tempx(1)
      Tbrbuf(indx2, row) = tempx(2)
      IF (row >= Nrows) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wtbcdd


SUBROUTINE wtbcdc(Nrows, Nindex, Index, Len, Val, Tbrbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: Nindex
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Index
   CHARACTER(1), INTENT(IN), DIMENSION(Len, Nrows) :: Val
   REAL, INTENT(OUT), DIMENSION(Nindex, Nrows) :: Tbrbuf
   !
   ! Local variable declarations
   !
   INTEGER :: indx, l, lenw, row
   INTEGER, DIMENSION(20) :: temp
   CHARACTER(80) :: tempc
   REAL, DIMENSION(20) :: tempx
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  Place column of character data into table buffer.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NROWS  - number of rows to be added to table buffer
   !  NINDEX - number of actual columns in table buffer
   !  INDEX  - actual columns being added to table buffer
   !  VAL    - columns of character values to be added to table buffer
   !  TBRBUF - table buffer

   !  + + + LOCAL VARIABLES + + +

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tempx, temp)

   !  + + + END SPECIFICATIONS + + +

   !  blank out temporary character string
   tempc = " "
   !  determine number of 4-character strings
   lenw = (Len + 3) / 4
   !  process each row
   DO row = 1, Nrows
      !     convert 1-character array to an array string
      WRITE(tempc(1:Len), 99002)(Val(l, row), l = 1, Len)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(80A1)
      !     read back into an integer array
      READ(tempc, 99001)(temp(l), l = 1, lenw)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(20A4)
      !     move into table buffer
      indx = Index
      DO l = 1, lenw
         !        real equivalent of integer is moved into table buffer
         Tbrbuf(indx, row) = tempx(l)
         indx = indx + 1
      END DO
   END DO

END SUBROUTINE wtbcdc
