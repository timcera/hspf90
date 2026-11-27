!

SUBROUTINE zcbchr(Ccbid, Cfld, Zerr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Perform AIDE character response callback.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ccbid
   INTEGER, INTENT(IN) :: Cfld
   INTEGER, INTENT(INOUT) :: Zerr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CCBID  - field call back id number
   !  CFLD   - current field id number
   !  ZERR   - error from call back

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zcbch1, zcbch2, zcbch3, zcbch4, zcbch5, zcbch6, zcbch7, zcbch8, zcbch9

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ccbid == 0) THEN
      !     no call back
      Zerr = 0
   ELSE IF (Ccbid == 1) THEN
      CALL zcbch1(Cfld, Zerr)
   ELSE IF (Ccbid == 2) THEN
      CALL zcbch2(Cfld, Zerr)
   ELSE IF (Ccbid == 3) THEN
      CALL zcbch3(Cfld, Zerr)
   ELSE IF (Ccbid == 4) THEN
      CALL zcbch4(Cfld, Zerr)
   ELSE IF (Ccbid == 5) THEN
      CALL zcbch5(Cfld, Zerr)
   ELSE IF (Ccbid == 6) THEN
      CALL zcbch6(Cfld, Zerr)
   ELSE IF (Ccbid == 7) THEN
      CALL zcbch7(Cfld, Zerr)
   ELSE IF (Ccbid == 8) THEN
      CALL zcbch8(Cfld, Zerr)
   ELSE IF (Ccbid == 9) THEN
      CALL zcbch9(Cfld, Zerr)
   ELSE
      WRITE(99, *) "BAD CHARACTER CALLBACK ID:", Ccbid, Cfld
      Zerr = 0
   END IF

   IF (Zerr == -1) THEN
      WRITE(99, *) "CALLED CHARACTER DUMMY CALLBACK:", Ccbid
      Zerr = 0
   END IF

END SUBROUTINE zcbchr


SUBROUTINE zcbfld(Fcbid, Cfld, Zerr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Perform AIDE field change callback.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fcbid
   INTEGER, INTENT(IN) :: Cfld
   INTEGER, INTENT(INOUT) :: Zerr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FCBID  - field call back id number
   !  CFLD   - current field id number
   !  ZERR   - error from call back

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zcbfl1, zcbfl2, zcbfl3, zcbfl4, zcbfl5, zcbfl6, zcbfl7, zcbfl8, zcbfl9

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Fcbid == 0) THEN
      !     no call back
      Zerr = 0
   ELSE IF (Fcbid == 1) THEN
      CALL zcbfl1(Cfld, Zerr)
   ELSE IF (Fcbid == 2) THEN
      CALL zcbfl2(Cfld, Zerr)
   ELSE IF (Fcbid == 3) THEN
      CALL zcbfl3(Cfld, Zerr)
   ELSE IF (Fcbid == 4) THEN
      CALL zcbfl4(Cfld, Zerr)
   ELSE IF (Fcbid == 5) THEN
      CALL zcbfl5(Cfld, Zerr)
   ELSE IF (Fcbid == 6) THEN
      CALL zcbfl6(Cfld, Zerr)
   ELSE IF (Fcbid == 7) THEN
      CALL zcbfl7(Cfld, Zerr)
   ELSE IF (Fcbid == 8) THEN
      CALL zcbfl8(Cfld, Zerr)
   ELSE IF (Fcbid == 9) THEN
      CALL zcbfl9(Cfld, Zerr)
   ELSE
      WRITE(99, *) "BAD FIELD CALLBACK ID:", Fcbid, Cfld
      Zerr = 0
   END IF

   IF (Zerr == -1) THEN
      WRITE(99, *) "CALLED FIELD DUMMY CALLBACK:", Fcbid
      Zerr = 0
   END IF

END SUBROUTINE zcbfld


SUBROUTINE zcbext(Xcbid, Zerr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Perform AIDE screen exit callback.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Xcbid
   INTEGER, INTENT(INOUT) :: Zerr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  XCBID  - exit call back id number
   !  ZERR   - error from call back

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zcbex1, zcbex2, zcbex3, zcbex4, zcbex5, zcbex6, zcbex7, zcbex8, zcbex9

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Xcbid == 0) THEN
      !     no call back
      Zerr = 0
   ELSE IF (Xcbid == 1) THEN
      CALL zcbex1(Zerr)
   ELSE IF (Xcbid == 2) THEN
      CALL zcbex2(Zerr)
   ELSE IF (Xcbid == 3) THEN
      CALL zcbex3(Zerr)
   ELSE IF (Xcbid == 4) THEN
      CALL zcbex4(Zerr)
   ELSE IF (Xcbid == 5) THEN
      CALL zcbex5(Zerr)
   ELSE IF (Xcbid == 6) THEN
      CALL zcbex6(Zerr)
   ELSE IF (Xcbid == 7) THEN
      CALL zcbex7(Zerr)
   ELSE IF (Xcbid == 8) THEN
      CALL zcbex8(Zerr)
   ELSE IF (Xcbid == 9) THEN
      CALL zcbex9(Zerr)
   ELSE
      WRITE(99, *) "BAD EXIT CALLBACK ID:", Xcbid
      Zerr = 0
   END IF

   IF (Zerr == -1) THEN
      WRITE(99, *) "CALLED EXIT DUMMY CALLBACK:", Xcbid
      Zerr = 0
   END IF

END SUBROUTINE zcbext


SUBROUTINE zcbsst(Lclbst)
   USE hspf_callback_state, ONLY: &
         clbstr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set common block string containing needed
   !  information for callback routines.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), DIMENSION(80), INTENT(IN) :: Lclbst

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LCLBST - character array containing information

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 80
   CALL copyc(i, Lclbst, CLbstr)

END SUBROUTINE zcbsst


SUBROUTINE zcbgst(Lclbst)
   USE hspf_callback_state, ONLY: &
         clbstr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get common block string containing needed
   !  information for callback routines.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), DIMENSION(80), INTENT(OUT) :: Lclbst

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LCLBST - character array containing information

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 80
   CALL copyc(i, CLbstr, Lclbst)

END SUBROUTINE zcbgst


SUBROUTINE qsetcb(Lcbcid, Lcbfid, Lcbxid)
   USE hspf_callback_state, ONLY: &
         cbchid, &
         cbflid, &
         cbexid
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set common block callback IDs for character response,
   !  field exit, and screen exit events.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lcbcid
   INTEGER, INTENT(IN) :: Lcbfid
   INTEGER, INTENT(IN) :: Lcbxid

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LCBCID - character response event callback ID
   !  LCBFID - field exit event callback ID
   !  LCBXID - screen exit event callback ID

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CBchid = Lcbcid
   CBflid = Lcbfid
   CBexid = Lcbxid

END SUBROUTINE qsetcb
