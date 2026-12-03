! SUBROUTINE wmsgtw was moved from '../ZTWDMF.F90'
SUBROUTINE wmsgtw(id, buf)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  returns window name (may have other uses later)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: id
   CHARACTER(*), INTENT(OUT) :: buf

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ID      - index of character variable to return (not yet used)
   !  BUF     - character variable

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (id > 0) buf = zscnam

END SUBROUTINE wmsgtw


! SUBROUTINE wmsgfd was moved from '../ZTWDMF.F90'
SUBROUTINE wmsgfd(lfdfmt)
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get field selected information for a 2d parm screen.
   !  * * * This routine is specific to the GenScn system       * * *
   !  * * * program and resides here to keep AIDE common blocks * * *
   !  * * * within the same code group.                         * * *

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(8), INTENT(OUT), DIMENSION(30) :: lfdfmt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LFDFMT - field name

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (nflds > 30) THEN
      !     this should not happen for the purposes of this routine
      WRITE(99, *) "BIG PROBLEM in WMSGFD: NFLDS > 30, NFLDS =", nflds
      j = 30
   ELSE
      !     use all available fields
      j = nflds
   END IF

   DO i = 1, j
      lfdfmt(i) = fdfmt(i)
   END DO

END SUBROUTINE wmsgfd


! SUBROUTINE wmsgpn was moved from '../ZTWDMF.F90'
SUBROUTINE wmsgpn(wdmsfl, dsn, gnum, pname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Return the PNAME values from a table dataset.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   CHARACTER(1), INTENT(OUT), DIMENSION(12, 30) :: pname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  GNUM   - group number in data set
   !  PNAME  - array of PNAMEs for fields in table

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, class, cont, dpos, drec, glen, id, ilen, mlen, olen, order, tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxdv, wdnxps, wmsbcs, wmsfbc, wmsgte, wmsskb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get first block control word for group
   CALL wmsfbc(wdmsfl, dsn, gnum, drec, dpos, bcword)
   loop_1_1: DO

      !     look through group for matching ids
      IF (bcword > 0) THEN
         !        split block control word
         CALL wmsbcs(bcword, class, id, order, tlen)
         !        do ids match
         IF (id == 20) THEN
            !           PNAME id, get the text
            ilen = 12
            glen = 0
            mlen = 0
            CALL wmsgte(wdmsfl, tlen, ilen, drec, dpos, glen, mlen, olen, pname(1, order), cont)
         ELSE
            !           ids dont match, skip to next BCWORD
            CALL wmsskb(wdmsfl, tlen, drec, dpos)
         END IF
         !        get the next block control word
         CALL wdnxdv(wdmsfl, drec, dpos, bcword)
      END IF
      IF (bcword <= 0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE wmsgpn


! SUBROUTINE wmsgtv was moved from '../ZTWDMF.F90'
SUBROUTINE wmsgtv(colno, init, vtext, retcod)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get valid values for a specified field of the current
   !  parm2 screen.
   !  * * * This routine is specific to GenScn          * * *
   !  * * * and resides here to keep AIDE common blocks * * *
   !  * * * within the same code group.                 * * *

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: colno
   INTEGER, INTENT(IN) :: init
   CHARACTER(1), INTENT(OUT), DIMENSION(80) :: vtext
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  COLNO  - column number (field) to get valid/invalid values
   !  INIT   - get the first of these values
   !  VTEXT  - valid value text
   !  RETCOD - return code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   INTEGER, SAVE :: ipos

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: cb
   INTEGER :: i, iend, ilen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cb = " "
   i = 80
   CALL zipc(i, cb, vtext)

   ilen = flen(colno)
   IF (init == 1) THEN
      !     want to get the first valid/invalid value for this field
      ipos = 0
      IF (colno/=1) THEN
         !        calculate where to start in response string
         DO i = 2, colno
            ipos = ipos + (ccnt(i - 1) * flen(i - 1))
         END DO
      END IF
   END IF

   DO i = 1, ilen
      vtext(i) = rspstr(ipos + i)
   END DO

   !  calculate end of this field's responses
   iend = 0
   DO i = 1, colno
      iend = iend + (ccnt(i) * flen(i))
   END DO

   IF (ipos + ilen < iend) THEN
      !     still more to get
      ipos = ipos + ilen
      retcod = 0
   ELSE
      !     all done
      retcod = -1
   END IF

END SUBROUTINE wmsgtv


! SUBROUTINE wmsgth was moved from '../ZTWDMF.F90'
SUBROUTINE wmsgth(genptr, fptr)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get help pointers for the current parm2 screen.
   !  * * * This routine is specific to GenScn          * * *
   !  * * * and resides here to keep AIDE common blocks * * *
   !  * * * within the same code group.                 * * *

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: genptr
   INTEGER, INTENT(OUT), DIMENSION(64) :: fptr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GENPTR - pointer to general help
   !  FPTR   - pointers to field specific help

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

   genptr = gptr
   DO i = 1, 64
      fptr(i) = hptr(i)
   END DO

END SUBROUTINE wmsgth
