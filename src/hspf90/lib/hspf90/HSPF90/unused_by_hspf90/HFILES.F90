! SUBROUTINE filtsf was moved from '../HFILES.F90'
SUBROUTINE filtsf
   USE hspf_file_block_state, ONLY: &
         numfil, &
         funit, &
         ftype, &
         fname
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Close and reopen tsf files

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: acc, stat
   CHARACTER(30) :: frm
   INTEGER :: i, rcl, ret

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL filopn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, NUmfil
      IF (FType(i) == "FEQTSF") THEN
         !         this is an feq tsf file
         CLOSE(UNIT = FUnit(i))
         acc = "SEQUENTIAL"
         frm = "UNFORMATTED"
         rcl = 0
         stat = "UNKNOWN"
         CALL filopn(acc, frm, rcl, stat, FUnit(i), FName(i), ret)
      END IF
   END DO

END SUBROUTINE filtsf


! SUBROUTINE repfil was moved from '../HFILES.F90'
SUBROUTINE repfil(Oldfil, Newfil)
   USE hspf_file_block_state, ONLY: &
         fname
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Replace a file name in common block with a new name from a new
   !     scenario.  Called from NEWAQT in GenScn, resides here to use
   !     the files common block.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(64), INTENT(IN) :: Oldfil
   CHARACTER(64), INTENT(IN) :: Newfil

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OLDFIL  - name of file in old scenario
   !     NEWFIL  - name of file in new scenario

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 1
   Loop_1_1: DO
      IF (FName(i) == Oldfil) THEN
         !         this is the one to change
         FName(i) = Newfil
         i = 101
      ELSE
         i = i + 1
      END IF
      IF (i > 100) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE repfil


! SUBROUTINE hsvrsn was moved from '../HFILES.F90'
SUBROUTINE hsvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     hspf library.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FVERSN.INC'

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE hsvrsn
