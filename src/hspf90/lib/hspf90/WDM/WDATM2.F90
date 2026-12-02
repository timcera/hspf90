!

SUBROUTINE wadgtn(Messfl, Atind, Atnam)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  given attribute index, return attribute name

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Atind
   CHARACTER(1), DIMENSION(6), INTENT(OUT) :: Atnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL  - Fortran unit number for WDM message file
   !  ATIND   - attribute index
   !  ATNAM   - attribute name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdsagy

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wdsagy(Messfl, Atind, Atnam, i, i, i, i, i)

END SUBROUTINE wadgtn


SUBROUTINE wadgra(Messfl, Dptr, Attyp, Atmin, Atmax)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get the min and max values for an attribute off the message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Dptr
   INTEGER, INTENT(IN) :: Attyp
   REAL, INTENT(OUT) :: Atmin
   REAL, INTENT(OUT) :: Atmax

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  DPTR   - pointer to start of details for this attribute
   !  ATTYP  - attribute type
   !  ATMIN  - minimum value for attribute
   !  ATMAX  - maximum value for attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, dpos, drec, i, id, tlen
   INTEGER, DIMENSION(2) :: ival
   REAL, DIMENSION(2) :: rval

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

      !     loop through details until range is found
      IF (id == 3) THEN
         !        range found
         DO i = 1, 2
            !           get min and max off message file
            CALL wdnxdv(Messfl, drec, dpos, ival(i))
         END DO
         IF (Attyp == 1) THEN
            Atmin = ival(1)
            Atmax = ival(2)
         ELSE
            Atmin = rval(1)
            Atmax = rval(2)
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

END SUBROUTINE wadgra


SUBROUTINE wadgva(Messfl, Dptr, Mxlen, Clen, Satval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get the valid values for an attribute off the message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Dptr
   INTEGER, INTENT(IN) :: Mxlen
   INTEGER, INTENT(OUT) :: Clen
   CHARACTER(1), DIMENSION(Mxlen), INTENT(OUT) :: Satval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  DPTR   - pointer to start of details for this attribute
   !  MXLEN  - maximum length of valid values
   !  CLEN   - total length of valid values
   !  SATVAL - array of valid values for attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, cont, dpos, drec, glen, i, id, mlen, olen, opos, tlen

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
   Loop_1_2: DO

      !     loop through details until valid is found
      IF (id == 4) THEN
         !        valids found
         glen = 0
         mlen = 0
         i = 130
         opos = 1
         Loop_2_1: DO
            CALL wmsgte(Messfl, tlen, i, drec, dpos, glen, mlen, olen, Satval(opos), cont)
            opos = opos + olen
            IF (cont/=1) THEN
               id = 0
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      ELSE
         !        skip to the next block of info
         CALL wmsskb(Messfl, tlen, drec, dpos)
         CALL wdnxdv(Messfl, drec, dpos, bcword)
         CALL watwds(bcword, id, tlen)
      END IF
      IF (id <= 0) THEN

         Clen = tlen
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE wadgva


! SUBROUTINE wadgdf is unused by hspf90 and was moved to 'unused_by_hspf90/WDATM2.F90'


! SUBROUTINE wadgds is unused by hspf90 and was moved to 'unused_by_hspf90/WDATM2.F90'


! SUBROUTINE wadghl is unused by hspf90 and was moved to 'unused_by_hspf90/WDATM2.F90'
