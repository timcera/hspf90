!     utsort.f 2.1 9/4/91

! SUBROUTINE asrtc is unused by hspf90 and was moved to 'unused_by_hspf90/UTSORT.F90'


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


! SUBROUTINE asrtip is unused by hspf90 and was moved to 'unused_by_hspf90/UTSORT.F90'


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


! SUBROUTINE asrtrp is unused by hspf90 and was moved to 'unused_by_hspf90/UTSORT.F90'


! SUBROUTINE asrtd is unused by hspf90 and was moved to 'unused_by_hspf90/UTSORT.F90'


! SUBROUTINE asrtdp is unused by hspf90 and was moved to 'unused_by_hspf90/UTSORT.F90'
