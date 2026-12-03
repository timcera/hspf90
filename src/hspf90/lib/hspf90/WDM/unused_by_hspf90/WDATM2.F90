! SUBROUTINE wadgdf was moved from '../WDATM2.F90'
SUBROUTINE wadgdf(Messfl, Dptr, Attyp, Atdef)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get the default value for an attribute off the message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Dptr
   INTEGER, INTENT(IN) :: Attyp
   REAL, INTENT(OUT) :: Atdef

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  DPTR   - pointer to start of details for this attribute
   !  ATTYP  - attribute type
   !  ATDEF  - default value for attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, dpos, drec, i, id, ival, tlen
   REAL :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rval, ival)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL watwds, wdnxdv, wdprps, wdptsp, wmsskb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wdptsp(Dptr, drec, dpos)
   !  back up one data value, then get the next one to get first value
   CALL wdprps(Messfl, drec, dpos, i)
   CALL wdnxdv(Messfl, drec, dpos, bcword)
   CALL watwds(bcword, id, tlen)
   Loop_1_1: DO

      !     loop through details until default is found
      IF (id == 5) THEN
         !        default found
         CALL wdnxdv(Messfl, drec, dpos, ival)
         IF (Attyp == 1) THEN
            Atdef = ival
         ELSE
            Atdef = rval
         END IF
         id = 0
      ELSE
         !        skip to the next block of info
         CALL wmsskb(Messfl, tlen, drec, dpos)
         CALL wdnxdv(Messfl, drec, dpos, bcword)
         CALL watwds(bcword, id, tlen)
      END IF
      IF (id <= 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wadgdf


! SUBROUTINE wadgds was moved from '../WDATM2.F90'
SUBROUTINE wadgds(Messfl, Dptr, Sadesc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get the description for an attribute off the message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Dptr
   CHARACTER(1), DIMENSION(47), INTENT(OUT) :: Sadesc

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  DPTR   - pointer to start of details for this attribute
   !  SADESC - description for attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, cont, dpos, drec, glen, i, id, mlen, olen, tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL watwds, wdnxdv, wdprps, wdptsp, wmsgte, wmsskb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wdptsp(Dptr, drec, dpos)
   !  back up one data value, then get the next one to get first value
   CALL wdprps(Messfl, drec, dpos, i)
   CALL wdnxdv(Messfl, drec, dpos, bcword)
   CALL watwds(bcword, id, tlen)
   Loop_1_1: DO

      !     loop through details until description is found
      IF (id == 6) THEN
         !        description found
         glen = 0
         mlen = 0
         i = 47
         CALL wmsgte(Messfl, tlen, i, drec, dpos, glen, mlen, olen, Sadesc, cont)
         id = 0
      ELSE
         !        skip to the next block of info
         CALL wmsskb(Messfl, tlen, drec, dpos)
         CALL wdnxdv(Messfl, drec, dpos, bcword)
         CALL watwds(bcword, id, tlen)
      END IF
      IF (id <= 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wadgds


! SUBROUTINE wadghl was moved from '../WDATM2.F90'
SUBROUTINE wadghl(Messfl, Dptr, Tlen, Drec, Dpos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get the length and starting record/pos of the help info
   !  for an attribute off the message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Dptr
   INTEGER, INTENT(OUT) :: Tlen
   INTEGER, INTENT(OUT) :: Drec
   INTEGER, INTENT(OUT) :: Dpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  DPTR   - pointer to start of details for this attribute
   !  TLEN   - length of help info (0 - no help)
   !  DREC   - record on which help info starts
   !  DPOS   - position on record where help starts

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, i, id

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL watwds, wdnxdv, wdprps, wdptsp, wmsskb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wdptsp(Dptr, Drec, Dpos)
   !  back up one data value, then get the next one to get first value
   CALL wdprps(Messfl, Drec, Dpos, i)
   CALL wdnxdv(Messfl, Drec, Dpos, bcword)
   CALL watwds(bcword, id, Tlen)
   Loop_1_1: DO

      !     loop through details until help is found
      IF (id == 7) THEN
         !        start of help found
         id = 0
      ELSE
         !        skip to the next block of info
         CALL wmsskb(Messfl, Tlen, Drec, Dpos)
         CALL wdnxdv(Messfl, Drec, Dpos, bcword)
         CALL watwds(bcword, id, Tlen)
      END IF
      IF (id <= 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wadghl
