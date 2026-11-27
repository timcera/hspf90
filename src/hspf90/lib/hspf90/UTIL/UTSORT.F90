!     utsort.f 2.1 9/4/91

SUBROUTINE asrtc(Opt, Len, Cnt, Cval, Pos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     sorts character strings

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opt
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Cnt
   CHARACTER(1), INTENT(INOUT), DIMENSION(Len, Cnt) :: Cval
   INTEGER, INTENT(INOUT), DIMENSION(Cnt) :: Pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPT    - sort option
   !              0 - sort in place
   !              1 - move values in array to sorted position
   !     LEN    - length of string to sort
   !     CNT    - count of string to sort
   !     CVAL   - array of character strings to sort
   !     POS    - array containing sorted order of strings

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(64) :: cdum
   INTEGER :: done, i, j, jpt, jpt1, k

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set default positions(assume in order)
   DO i = 1, Cnt
      Pos(i) = i
   END DO

   !     make a pointer to alpha list of names with bubble sort
   DO i = Cnt, 2, -1
      DO j = 1, i - 1
         jpt = Pos(j)
         jpt1 = Pos(j + 1)
         k = 0
         done = 0
         Loop_3_1: DO
            k = k + 1
            IF (Cval(k, jpt) > Cval(k, jpt1)) THEN
               Pos(j + 1) = jpt
               Pos(j) = jpt1
               done = 1
            ELSE IF (Cval(k, jpt) < Cval(k, jpt1)) THEN
               !             dont exchange
               done = 1
            END IF
            IF (k >= 6 .OR. done/=0) EXIT Loop_3_1
         END DO Loop_3_1
      END DO
   END DO

   IF (Opt == 1) THEN
      !       move character values to their sorted positions
      DO i = 1, Cnt
         IF (Pos(i)/=i) THEN
            !           need to move characters, first save whats in target space
            CALL chrchr(Len, Cval(1, i), cdum)
            !           move sorted data to target position
            CALL chrchr(Len, Cval(1, Pos(i)), Cval(1, i))
            !           move temp data to source position
            CALL chrchr(Len, cdum, Cval(1, Pos(i)))

            !           find the pointer to the other value we are moving
            j = i
            Loop_2_2: DO
               j = j + 1
               IF (Pos(j) == i) THEN
                  Pos(j) = Pos(i)
                  Pos(i) = i
                  EXIT Loop_2_2
               END IF
            END DO Loop_2_2
         END IF
      END DO
   END IF

END SUBROUTINE asrtc


SUBROUTINE asrti(Opt, Cnt, Ival, Pos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     sorts integers

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opt
   INTEGER, INTENT(IN) :: Cnt
   INTEGER, INTENT(INOUT), DIMENSION(Cnt) :: Ival
   INTEGER, INTENT(INOUT), DIMENSION(Cnt) :: Pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPT    - sort option
   !              0 - sort in place
   !              1 - move values in array to sorted position
   !     CNT    - count of integers to sort
   !     IVAL   - array of integers to sort
   !     POS    - array containing sorted order of integers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, itmp, j, jpt, jpt1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set default positions(assume in order)
   DO i = 1, Cnt
      Pos(i) = i
   END DO

   !     make a pointer to values with bubble sort
   DO i = Cnt, 2, -1
      DO j = 1, i - 1
         jpt = Pos(j)
         jpt1 = Pos(j + 1)
         IF (Ival(jpt) > Ival(jpt1)) THEN
            Pos(j + 1) = jpt
            Pos(j) = jpt1
         END IF
      END DO
   END DO

   IF (Opt == 1) THEN
      !       move integer values to their sorted positions
      DO i = 1, Cnt
         IF (Pos(i)/=i) THEN
            !           need to move characters, first save whats in target space
            itmp = Ival(i)
            !           move sorted data to target position
            Ival(i) = Ival(Pos(i))
            !           move temp data to source position
            Ival(Pos(i)) = itmp
            !           find the pointer to the other value we are moving
            j = i
            Loop_2_1: DO
               j = j + 1
               IF (Pos(j) == i) THEN
                  Pos(j) = Pos(i)
                  Pos(i) = i
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF
      END DO
   END IF

END SUBROUTINE asrti


SUBROUTINE asrtip(Cnt, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     sorts integers in their array

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnt
   INTEGER, INTENT(INOUT), DIMENSION(Cnt) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CNT    - count of integers to sort
   !     IVAL   - array of integers to sort

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, itmp, jpt, jpt1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     move integer values to their sorted positions
   DO i = Cnt, 2, -1
      DO jpt = 1, i - 1
         jpt1 = jpt + 1
         IF (Ival(jpt) > Ival(jpt1)) THEN
            itmp = Ival(jpt)
            Ival(jpt) = Ival(jpt1)
            Ival(jpt1) = itmp
         END IF
      END DO
   END DO

END SUBROUTINE asrtip


SUBROUTINE asrtr(Opt, Cnt, Rval, Pos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     sorts decimal numbers

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opt
   INTEGER, INTENT(IN) :: Cnt
   REAL, INTENT(INOUT), DIMENSION(Cnt) :: Rval
   INTEGER, INTENT(INOUT), DIMENSION(Cnt) :: Pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPT    - sort option
   !              0 - sort in place
   !              1 - move values in array to sorted position
   !     CNT    - count of decimal numbers to sort
   !     RVAL   - array of decimal numbers to sort
   !     POS    - array containing sorted order of decimal numbers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, jpt, jpt1
   REAL :: rtmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set default positions(assume in order)
   DO i = 1, Cnt
      Pos(i) = i
   END DO

   !     make a pointer to values with bubble sort
   DO i = Cnt, 2, -1
      DO j = 1, i - 1
         jpt = Pos(j)
         jpt1 = Pos(j + 1)
         IF (Rval(jpt) > Rval(jpt1)) THEN
            Pos(j + 1) = jpt
            Pos(j) = jpt1
         END IF
      END DO
   END DO

   IF (Opt == 1) THEN
      !       move decimal values to their sorted positions
      DO i = 1, Cnt
         IF (Pos(i)/=i) THEN
            !           need to move, first save whats in target space
            rtmp = Rval(i)
            !           move sorted data to target position
            Rval(i) = Rval(Pos(i))
            !           move temp data to source position
            Rval(Pos(i)) = rtmp
            !           find the pointer to the other value we are moving
            j = i
            Loop_2_1: DO
               j = j + 1
               IF (Pos(j) == i) THEN
                  Pos(j) = Pos(i)
                  Pos(i) = i
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF
      END DO
   END IF

END SUBROUTINE asrtr


SUBROUTINE asrtrp(Cnt, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     sorts decimal numbers in their array

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnt
   REAL, INTENT(INOUT), DIMENSION(Cnt) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CNT    - count of decimal numbers to sort
   !     RVAL   - array of decimal numbers to sort

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, jpt, jpt1
   REAL :: rtmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     move decimal numbers to their sorted positions
   DO i = Cnt, 2, -1
      DO jpt = 1, i - 1
         jpt1 = jpt + 1
         IF (Rval(jpt) > Rval(jpt1)) THEN
            rtmp = Rval(jpt)
            Rval(jpt) = Rval(jpt1)
            Rval(jpt1) = rtmp
         END IF
      END DO
   END DO

END SUBROUTINE asrtrp


SUBROUTINE asrtd(Opt, Cnt, Dval, Pos)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     sorts double precision numbers

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opt
   INTEGER, INTENT(IN) :: Cnt
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Cnt) :: Dval
   INTEGER, INTENT(INOUT), DIMENSION(Cnt) :: Pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPT    - sort option
   !              0 - sort in place
   !              1 - move values in array to sorted position
   !              2 - sort in place, quick move of zero to
   !                  first position
   !     CNT    - count of dprec numbers to sort
   !     DMIN   - minimum value to sort
   !     DMAX   - maximum value to sort
   !     DVAL   - array of dprec numbers to sort
   !     POS    - array containing sorted order of dprec numbers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: dtmp
   INTEGER :: i, izcnt, izfnd, j, jpt, jpt1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set default positions(assume in order)
   DO i = 1, Cnt
      Pos(i) = i
   END DO

   izcnt = 0
   izfnd = 0

   IF (Opt == 2) THEN
      !       quick move of zero to first position
      i = 0
      50 i = i + 1
      jpt = Pos(i)
      IF (Dval(jpt) > 0.0) THEN
         !           look for a zero to move
         IF (izfnd <= i) THEN
            !             have never looked later than here
            j = i + 1
         ELSE
            !             already looked past here, dont look again
            j = izfnd + 1
         END IF
         Loop_1_1: DO
            IF (Dval(j) <= 0.0) THEN
               !               switch
               Pos(i) = j
               Pos(j) = jpt
               izcnt = i
               izfnd = j
               !               kick out
               j = Cnt
            ELSE
               !               still looking
               j = j + 1
            END IF
            IF (j >= Cnt) EXIT Loop_1_1
         END DO Loop_1_1
      ELSE
         !           zero here
         izcnt = i
      END IF
      IF (izfnd < Cnt) GOTO 50
      WRITE(99, *) "zero count in sort:", izcnt
   ELSE
      !       no quick move of zero to first position
      izcnt = 0
   END IF

   !     make a pointer to values with bubble sort
   DO i = Cnt, izcnt + 2, -1
      DO j = izcnt + 1, i - 1
         jpt = Pos(j)
         jpt1 = Pos(j + 1)
         IF (Dval(jpt) > Dval(jpt1)) THEN
            Pos(j + 1) = jpt
            Pos(j) = jpt1
         END IF
      END DO
   END DO

   IF (Opt == 1) THEN
      !       move integer values to their sorted positions
      DO i = 1, Cnt
         IF (Pos(i)/=i) THEN
            !           need to move characters, first save whats in target space
            dtmp = Dval(i)
            !           move sorted data to target position
            Dval(i) = Dval(Pos(i))
            !           move temp data to source position
            Dval(Pos(i)) = dtmp
            !           find the pointer to the other value we are moving
            j = i
            Loop_2_2: DO
               j = j + 1
               IF (Pos(j) == i) THEN
                  Pos(j) = Pos(i)
                  Pos(i) = i
                  EXIT Loop_2_2
               END IF
            END DO Loop_2_2
         END IF
      END DO
   END IF

END SUBROUTINE asrtd


SUBROUTINE asrtdp(Cnt, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     sorts double precision numbers in their array

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnt
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Cnt) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CNT    - count of decimal numbers to sort
   !     DVAL   - array of dprec numbers to sort

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: dtmp
   INTEGER :: i, jpt, jpt1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     move dprec numbers to their sorted positions
   DO i = Cnt, 2, -1
      DO jpt = 1, i - 1
         jpt1 = jpt + 1
         IF (Dval(jpt) > Dval(jpt1)) THEN
            dtmp = Dval(jpt)
            Dval(jpt) = Dval(jpt1)
            Dval(jpt1) = dtmp
         END IF
      END DO
   END DO

END SUBROUTINE asrtdp
