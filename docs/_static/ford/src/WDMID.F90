!

! SUBROUTINE wdiini is unused by hspf90 and was moved to 'unused_by_hspf90/WDMID.F90'

! SUBROUTINE widadd is unused by hspf90 and was moved to 'unused_by_hspf90/WDMID.F90'

! SUBROUTINE wud2id is unused by hspf90 and was moved to 'unused_by_hspf90/WDMID.F90'

SUBROUTINE wua2id(Wdmsfl, Dsn, Wdid, Id)
   USE hspf_wdm_identifier_state, ONLY: widcnt, &
         widfun, &
         widbse, &
         widnam
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert a wdm unit number or 4 char id and dsn to an id

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(4), INTENT(IN) :: Wdid
   INTEGER, INTENT(INOUT) :: Id

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - unit number of wdm file
   !  DSN    - dataset number
   !  ID     - id for unit number and dsn
   !  WDID   - wdm file identifier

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

   IF (Wdid == "    ") THEN
      !     calculate id based on wdm file unit number
      i = 0
      Id = 0
      Loop_1_1: DO
         i = i + 1
         IF (Wdmsfl == WIdfun(i)) Id = WIdbse(i) + Dsn
         IF (Id/=0 .OR. i >= WIdcnt) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !     calculate id based on 4 character identifier
      i = 0
      Id = 0
      Loop_1_2: DO
         i = i + 1
         IF (Wdid == WIdnam(i)) Id = WIdbse(i) + Dsn
         IF (Id/=0 .OR. i >= WIdcnt) EXIT Loop_1_2
      END DO Loop_1_2
   END IF

END SUBROUTINE wua2id


SUBROUTINE wid2ud(Wdflg, Id, Wdmsfl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert an id to a wdm unit number and dsn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdflg
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(OUT) :: Wdmsfl
   INTEGER, INTENT(OUT) :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDFLG  - wdm unit number flag, > 0 means id is actual dsn
   !  ID     - id for unit number and dsn
   !  WDMSFL - unit number of wdm file
   !  DSN    - dataset number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: wdid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wid2ua

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wid2ua(Wdflg, Id, Wdmsfl, Dsn, wdid)

END SUBROUTINE wid2ud


SUBROUTINE wid2ua(Wdflg, Id, Wdmsfl, Dsn, Wdid)
   USE hspf_wdm_identifier_state, ONLY: widcnt, &
         widfun, &
         widbse, &
         widnam
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert an id to a wdm unit number and dsn and return text id

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdflg
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(OUT) :: Wdmsfl
   INTEGER, INTENT(OUT) :: Dsn
   CHARACTER(4), INTENT(OUT) :: Wdid

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDFLG  - wdm unit number flag, > 0 means id is actual dsn
   !  ID     - id for unit number and dsn
   !  WDMSFL - unit number of wdm file
   !  DSN    - dataset number
   !  WDID   - character identifier for wdm file

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Wdflg > 0) THEN
      !     not using this scheme
      Wdmsfl = Wdflg
      Dsn = Id
      Wdid = "    "
   ELSE
      !     figure out what id
      i = 0
      j = 0
      Loop_1_1: DO
         i = i + 1
         IF (i >= WIdcnt) THEN
            j = 1
         ELSE IF (Id < WIdbse(i + 1)) THEN
            j = 1
         END IF
         IF (j == 1) THEN
            Wdmsfl = WIdfun(i)
            Dsn = Id - WIdbse(i)
            Wdid = WIdnam(i)
         END IF
         IF (j/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE wid2ua


SUBROUTINE wch2ud(Wdid, Wdmsfl)
   USE hspf_wdm_identifier_state, ONLY: mxwdid, &
         widfun, &
         widnam
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  given a 4 character wdm file id, find the wdm file unit number

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(4), INTENT(IN) :: Wdid
   INTEGER, INTENT(OUT) :: Wdmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - unit number of wdm file
   !  WDID   - character identifier for wdm file

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 0
   j = 0
   Loop_1_1: DO
      i = i + 1
      IF (Wdid == WIdnam(i)) THEN
         !        this is the wdm id
         Wdmsfl = WIdfun(i)
         j = 1
      END IF
      IF (j/=0 .OR. i >= MXWDID) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wch2ud
