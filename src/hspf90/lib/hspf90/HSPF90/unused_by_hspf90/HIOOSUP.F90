! SUBROUTINE putosu was moved from '../HIOOSUP.F90'
SUBROUTINE putosu(Key, Osubf1, Osubf2, Osubf3, Osubf4, Osubf5, Osubf6, Osubf7, Osubf8, Osubf9, &
      & Osub10, Osub11)
   USE hspf_osup_state, ONLY: &
         osupm
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write an OSUP line

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Key
   INTEGER, INTENT(IN) :: Osubf1
   INTEGER, INTENT(IN) :: Osubf2
   INTEGER, INTENT(IN) :: Osubf3
   INTEGER, INTENT(IN) :: Osubf4
   INTEGER, INTENT(IN) :: Osubf5
   INTEGER, INTENT(IN) :: Osubf6
   INTEGER, INTENT(IN) :: Osubf7
   INTEGER, INTENT(IN) :: Osubf8
   INTEGER, INTENT(IN) :: Osubf9
   INTEGER, INTENT(IN) :: Osub10
   INTEGER, INTENT(IN) :: Osub11

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEY    - record number
   !     OSUBF1 - ???
   !     OSUBF2 - ???
   !     OSUBF3 - ???
   !     OSUBF4 - ???
   !     OSUBF5 - ???
   !     OSUBF6 - ???
   !     OSUBF7 - ???
   !     OSUBF8 - ???
   !     OSUBF9 - ???
   !     OSUB10 - ???
   !     OSUB11 - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   OSupm(1, Key) = Osubf1
   OSupm(2, Key) = Osubf2
   OSupm(3, Key) = Osubf3
   OSupm(4, Key) = Osubf4
   OSupm(5, Key) = Osubf5
   OSupm(6, Key) = Osubf6
   OSupm(7, Key) = Osubf7
   OSupm(8, Key) = Osubf8
   OSupm(9, Key) = Osubf9
   OSupm(10, Key) = Osub10
   OSupm(11, Key) = Osub11

END SUBROUTINE putosu
