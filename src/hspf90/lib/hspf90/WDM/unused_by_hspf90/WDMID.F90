! SUBROUTINE wdiini was moved from '../WDMID.F90'
SUBROUTINE wdiini
   USE hspf_wdm_identifier_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  initialize CWDMID common block

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   WIdcnt = 0
   WIdbse(1) = 0

END SUBROUTINE wdiini


! SUBROUTINE widadd was moved from '../WDMID.F90'
SUBROUTINE widadd(Wdmsfl, Mxdsn, Wdid)
   USE hspf_wdm_identifier_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  save information about a wdm file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Mxdsn
   CHARACTER(4), INTENT(IN) :: Wdid

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - unit number of new wdm file
   !  MXDSN  - maximum allowed dataset number in new file
   !  WDID   - identifier of new wdm file

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ipos

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ipos = 0
   IF (WIdcnt > 0) THEN
      !     first make sure this label hasnt already been assigned
      DO i = 1, WIdcnt
         !           already assigned
         IF (WIdnam(i) == Wdid) ipos = i
      END DO
   END IF

   IF (ipos == 0) THEN
      !     go ahead and add new one
      WIdcnt = WIdcnt + 1
      WIdfun(WIdcnt) = Wdmsfl
      WIdnam(WIdcnt) = Wdid
      IF (WIdcnt < MXWDID) WIdbse(WIdcnt + 1) = WIdbse(WIdcnt) + Mxdsn
   ELSE
      !     just update info for this wdm id
      WIdfun(ipos) = Wdmsfl
   END IF

END SUBROUTINE widadd


! SUBROUTINE wud2id was moved from '../WDMID.F90'
SUBROUTINE wud2id(Wdmsfl, Dsn, Id)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert a wdm unit number and dsn to an id

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Id

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - unit number of wdm file
   !  DSN    - dataset number
   !  ID     - id for unit number and dsn

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: wdid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wua2id

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   wdid = "    "
   CALL wua2id(Wdmsfl, Dsn, wdid, Id)

END SUBROUTINE wud2id
