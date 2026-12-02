! SUBROUTINE ggtgla was moved from '../ADUTIL.F90'
SUBROUTINE ggtgla(glnam, glind, glaval)
   USE hspf_global_response_state, ONLY: &
         zglcnt, &
         zglavl, &
         zglnam
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get global response associated value for a given id and index

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(8), INTENT(IN) :: glnam
   INTEGER, INTENT(IN) :: glind
   INTEGER, INTENT(OUT) :: glaval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GLNAM  - global value name
   !  GLIND  - global value index number
   !  GLAVAL - global value assoc value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: id

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   id = 0
   glaval = -999
   loop_1_1: DO
      id = id + 1
      IF (glnam == zglnam(id)) THEN
         !        this is it
         glaval = zglavl(glind, id)
         id = zglcnt + 1
      END IF
      IF (id >= zglcnt) THEN

         !       didnt find it
         IF (id == zglcnt) WRITE(99, *) "problem in GGTGLA, didnt find", glnam, zglcnt
         EXIT loop_1_1
      END IF
   END DO loop_1_1

END SUBROUTINE ggtgla
