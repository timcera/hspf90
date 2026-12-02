!

SUBROUTINE wdsagy(Messfl, Saind, Sanam, Dptr, Satyp, Salen, Sarqwd, Saupfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: DSNMAX = 10

   !  + + + PURPOSE + + +
   !  gets general detail information about specified attribute

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Saind
   CHARACTER(1), DIMENSION(6), INTENT(IN) :: Sanam
   INTEGER, INTENT(OUT) :: Dptr
   INTEGER, INTENT(OUT) :: Satyp
   INTEGER, INTENT(OUT) :: Salen
   INTEGER, INTENT(OUT) :: Sarqwd
   INTEGER, INTENT(OUT) :: Saupfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - message file unit number
   !  SAIND  - attribute index number
   !  SANAM  - name of search attribute
   !  DPTR   - pointer to other details of attribute
   !  SALEN  - length of attribute
   !  SATYP  - type of attribute
   !  SARQWD - word containing attribute requirements by dsn type
   !  SAUPFG - attribute update flag

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(2, DSNMAX), SAVE :: attind
   INTEGER, SAVE :: dsinit
   INTEGER, DIMENSION(DSNMAX), SAVE :: dsn
   INTEGER, SAVE :: dsncnt

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: i, igot

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA dsinit/0/

   !  + + + EXTERNALS + + +
   EXTERNAL waddsi, wadgtl, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (dsinit == 0) THEN
      !     determine first and last attributes on data sets
      CALL waddsi(Messfl, DSNMAX, dsncnt, dsn, attind)
      dsinit = 1
   END IF

   i = 0
   igot = 0
   Loop_1_1: DO
      i = i + 1
      IF (Saind >= attind(1, i) .AND. Saind <= attind(2, i)) THEN
         !        attribute is on this data set
         igot = 1
         !        get all the label info
         CALL wadgtl(Messfl, dsn(i), Saind, Sanam, Dptr, Satyp, Salen, Sarqwd, Saupfg)
      END IF
      IF (igot/=0 .OR. i >= DSNMAX) THEN
         IF (igot == 0) THEN
            !           attribute index not found, set output arguments to undefined
            i = 6
            blnk = " "
            CALL zipc(i, blnk, Sanam)
            Dptr = 0
            Satyp = 0
            Salen = 0
            Sarqwd = 0
            Saupfg = 0
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wdsagy


SUBROUTINE wdbsac(Wdmsfl, Dsn, Messfl, Saind, Salen, Saval, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MLEN = 300

   !  + + + PURPOSE + + +
   !  adds (or modifies) character search attribute on given dsn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Saind
   INTEGER, INTENT(IN) :: Salen
   CHARACTER(1), DIMENSION(Salen), INTENT(IN) :: Saval
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number being modified
   !  MESSFL - message file unit number
   !  SAIND  - index number of attribute or
   !  highest attribure number if printing
   !  SALEN  - length of attribute
   !  SAVAL  - value of attribute
   !  RETCOD - return code indicating if add or mod was successful
   !  0 - successful
   !  -81 - data set does not exist
   !  -101 - incorrect character value for attribute
   !  -103 - no room on label for attribute
   !  -104 - data present, can't update attribute
   !  -105 - attribute not allowed for this type data set

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: c4dum
   INTEGER :: clen, cnum, delfg, dptr, i, j, k, ldsn, lwdmfl, psaval, rind, rrec, sarqwd, satyp, &
         & saupfg
   CHARACTER(1), DIMENSION(MLEN) :: lcbuf

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wadgva, wddpar, wddsck, wdrcup, wdsagy, wdsasp, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   delfg = 0
   Retcod = 0
   satyp = 3
   CALL wdsagy(Messfl, Saind, lcbuf(295), dptr, i, i, sarqwd, saupfg)
   !  get valid attribute values
   CALL wadgva(Messfl, dptr, MLEN, clen, lcbuf)
   !  determine number of valid values
   cnum = clen / Salen
   IF (cnum > 0) THEN
      !     valid values exist
      i = chkstr(Salen, cnum, Saval, lcbuf)
      !         not a valid character attribute value
      IF (i == 0) Retcod = -101
   END IF
   IF (Retcod == 0) THEN
      !     adjust wdm and dsn as needed
      CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
      !     does data set exist?
      CALL wddsck(lwdmfl, ldsn, rrec, Retcod)
      IF (Retcod == 0) THEN
         !        it does, get the label
         rind = wdrcgo(lwdmfl, rrec)
         !        is it ok to add/update the attribute?
         CALL wddpar(rrec, sarqwd, saupfg, WIbuff(1, rind), delfg, Retcod)
      END IF
   END IF
   IF (Retcod == 0) THEN
      !     add the attribute, first get where it starts
      CALL wdsasp(Saind, Salen, satyp, WIbuff(1, rind), psaval, Retcod)
      !         no problem, it was already on label so adding not required
      IF (Retcod == -102) Retcod = 0
      IF (psaval > 0) THEN
         !        ok to add/modify, do it
         k = -1
         DO i = 1, Salen, 4
            k = k + 1
            WRITE(c4dum, 99002)(Saval(j), j = i, i + 3)

            !           + + + OUTPUT FORMATS + + +
            99002 FORMAT(4A1)
            READ(c4dum, 99001) WIbuff(psaval + k, rind)

            !           + + + INPUT FORMATS + + +
            99001 FORMAT(a4)
         END DO
         CALL wdrcup(lwdmfl, rind)
      END IF
   END IF

END SUBROUTINE wdbsac


SUBROUTINE wdbsai(Wdmsfl, Dsn, Messfl, Saind, Salen, Saval, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  adds (or modifies) integer search attribute on given dsn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Saind
   INTEGER, INTENT(IN) :: Salen
   INTEGER, DIMENSION(Salen), INTENT(IN) :: Saval
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number being modified
   !  MESSFL - message file unit number
   !  SAIND  - index number of attribute or
   !  highest attribure number if printing
   !  SALEN  - length of attribute
   !  SAVAL  - value of attribute
   !  RETCOD - return code indicating if add or mod was successful
   !  0 - successful
   !  -81 - data set does not exist
   !  -103 - no room on label for attribute
   !  -104 - data present, can't update attribute
   !  -105 - attribute not allowed for this type data set
   !  -108 - incorrect integer value for attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delfg, dptr, i, i0, ichk, imax, imin, ldsn, lwdmfl, psaval, rind, rrec, sarqwd, &
         & satyp, saupfg
   REAL :: rmax, rmin
   CHARACTER(1), DIMENSION(6) :: tbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkint, wadgra, wddpar, wddsck, wdrcup, wdsagy, wdsasp, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   delfg = 0
   Retcod = 0
   satyp = 1
   CALL wdsagy(Messfl, Saind, tbuff, dptr, i, i, sarqwd, saupfg)
   !  get min, max, default for attribute
   CALL wadgra(Messfl, dptr, satyp, rmin, rmax)
   imin = INT(rmin, KIND=KIND(imin))
   imax = INT(rmax, KIND=KIND(imax))
   DO i = 1, Salen
      CALL chkint(imin, imax, i0, Saval(i), ichk)
      !         bad value for integer attribute
      IF (ichk == 0) Retcod = -108
   END DO
   IF (Retcod == 0) THEN
      !     adjust wdm and dsn as needed
      CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
      !     does data set exist
      CALL wddsck(lwdmfl, ldsn, rrec, Retcod)
      IF (Retcod == 0) THEN
         !        data set exists
         rind = wdrcgo(lwdmfl, rrec)
         !        is it ok to add/update the attribute?
         CALL wddpar(rrec, sarqwd, saupfg, WIbuff(1, rind), delfg, Retcod)
      END IF
   END IF
   IF (Retcod == 0) THEN
      !     add the attribute, first get where it starts
      CALL wdsasp(Saind, Salen, satyp, WIbuff(1, rind), psaval, Retcod)
      !         no problem, it was already on label so adding not required
      IF (Retcod == -102) Retcod = 0
      IF (psaval > 0) THEN
         !        ok to add/modify, do it
         DO i = 1, Salen
            WIbuff(psaval + i - 1, rind) = Saval(i)
         END DO
         CALL wdrcup(lwdmfl, rind)
      END IF
   END IF

END SUBROUTINE wdbsai


SUBROUTINE wdbsar(Wdmsfl, Dsn, Messfl, Saind, Salen, Saval, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  adds (or modifies) real search attribute on given dsn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Saind
   INTEGER, INTENT(IN) :: Salen
   REAL, DIMENSION(Salen), INTENT(IN) :: Saval
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number being modified
   !  MESSFL - message file unit number
   !  SAIND  - index number of attribute or
   !  highest attribure number if printing
   !  SALEN  - length of attribute
   !  SAVAL  - value of attribute
   !  RETCOD - flag indicating if modification or addition was successful
   !  0 - successful
   !  -81 - data set does not exist
   !  -103 - no room on label for attribute
   !  -104 - data present, can't update attribute
   !  -105 - attribute not allowed for this type data set
   !  -109 - incorrect real value for attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delfg, dptr, i, ichk, ldsn, lwdmfl, psaval, rind, rrec, sarqwd, satyp, saupfg
   REAL :: r0, rmax, rmin
   CHARACTER(1), DIMENSION(6) :: tbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkrea, wadgra, wddpar, wddsck, wdrcup, wdsagy, wdsasp, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   r0 = 0.0
   delfg = 0
   Retcod = 0
   satyp = 2
   CALL wdsagy(Messfl, Saind, tbuff, dptr, i, i, sarqwd, saupfg)
   CALL wadgra(Messfl, dptr, satyp, rmin, rmax)
   DO i = 1, Salen
      CALL chkrea(rmin, rmax, r0, Saval(i), ichk)
      IF (ichk == 0) Retcod = -109
   END DO
   IF (Retcod == 0) THEN
      !     adjust wdm and dsn as needed
      CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
      !     does data set exist
      CALL wddsck(lwdmfl, ldsn, rrec, Retcod)
      IF (Retcod == 0) THEN
         !        data set exists
         rind = wdrcgo(lwdmfl, rrec)
         !        is it ok to add/update the attribute?
         CALL wddpar(rrec, sarqwd, saupfg, WIbuff(1, rind), delfg, Retcod)
      END IF
   END IF
   IF (Retcod == 0) THEN
      !     add the attribute, first get where it starts
      CALL wdsasp(Saind, Salen, satyp, WIbuff(1, rind), psaval, Retcod)
      !         no problem, it was already on label so adding not required
      IF (Retcod == -102) Retcod = 0
      IF (psaval > 0) THEN
         !        ok to add/modify, do it
         DO i = 1, Salen
            WRbuff(psaval + i - 1, rind) = Saval(i)
         END DO
         CALL wdrcup(lwdmfl, rind)
      END IF
   END IF

END SUBROUTINE wdbsar


! SUBROUTINE wdbsad is unused by hspf90 and was moved to 'unused_by_hspf90/WDATRB.F90'


SUBROUTINE wdsafl(Saind, Tibuff, Sapos, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines where values for particular search attribute
   !  start within data-set label, returns 0 if attribute is
   !  not present

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Saind
   INTEGER(KIND=INT32), DIMENSION(512), INTENT(IN) :: Tibuff
   INTEGER, INTENT(INOUT) :: Sapos
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SAIND  - index of particular search attribute
   !  TIBUFF - buffer of search attributes
   !  SAPOS  - position of search attribute on label
   !  RETCOD - return code
   !  0 - attribute found, position returned
   !  -107 - attribute not present on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   Sapos = wdsasv(Saind, Tibuff)

   !       attribute not found
   IF (Sapos == 0) Retcod = -107

END SUBROUTINE wdsafl


SUBROUTINE wddpar(Rrec, Sarqwd, Saupfg, Tibuff, Delfg, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines if either data is present and attribute can't be updated
   !  or attribute is not allowed for this dataset type

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rrec
   INTEGER, INTENT(IN) :: Sarqwd
   INTEGER, INTENT(IN) :: Saupfg
   INTEGER(KIND=INT32), DIMENSION(512), INTENT(IN) :: Tibuff
   INTEGER, INTENT(IN) :: Delfg
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RREC   - record containing data-set label
   !  SARQWD - search attribute required word
   !  SAUPFG - flag indicating if attribute may be updated if data present
   !  0 - yes, 1 - no
   !  TIBUFF - array containing data-set label
   !  DELFG  - delete attribute indicator
   !  0 - not trying to delete
   !  1 - trying to delete
   !  RETCOD - return code
   !  0 - attribute can be added or updated
   !  -104 - data present, can't update attribue
   !  -105 - attribute not allowed for this type dataset
   !  -106 - attribute required for this type data set, can't delete

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dpflg, dstype
   INTEGER, DIMENSION(10) :: sareq

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wddtfg

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wattus

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   !  what type data set
   dstype = Tibuff(6)
   !  is data present
   dpflg = wddtfg(Rrec, Tibuff(1))
   !  determine required attributes for data sets
   CALL wattus(Sarqwd, sareq)
   IF (dpflg == 1 .AND. Saupfg == 1) THEN
      !     data present, cant update attribute
      Retcod = -104
   ELSE IF (sareq(dstype) == 0) THEN
      !     attribute not allowed for this type data set
      Retcod = -105
   ELSE IF (sareq(dstype) == 2 .AND. Delfg == 1) THEN
      !     attribute required for this type data set
      Retcod = -106
   END IF

END SUBROUTINE wddpar


SUBROUTINE wdsafi(Messfl, Safnam, Saind, Sanam, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXSAT = 480, MAXDSN = 10

   !  + + + PURPOSE + + +
   !  Given the attribute name SAFNAM, starting at attribute
   !  index SAIND, find the first attribute name which matches
   !  SAFNAM.  Return the index of the next attribute which
   !  also matches SAFNAM, if one exists.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(1), DIMENSION(6), INTENT(IN) :: Safnam
   INTEGER, INTENT(INOUT) :: Saind
   CHARACTER(1), DIMENSION(6), INTENT(IN) :: Sanam
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SAFNAM - character array containing attribute name to search for
   !  SAIND  - index of next matching attribute, if one exists,
   !  otherwise, index of matching attribute
   !  SANAM  - character array of first attribute name matching SAFNAM
   !  RETCOD - return code
   !  -110 - attributes not found on message file
   !  -111 - attribute name not found (no match)
   !  -112 - more attributes exist which match SAFNAM

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk
   INTEGER, SAVE :: i0, i6, sacnt
   INTEGER, DIMENSION(MXSAT), SAVE :: savind
   CHARACTER(1), DIMENSION(6, MXSAT), SAVE :: savnam

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(2, MAXDSN) :: attind
   INTEGER :: chk, curind, done, dsncnt, i, k, k1, lsaind
   INTEGER, DIMENSION(MAXDSN) :: dsnbuf
   CHARACTER(1), DIMENSION(6) :: tmpnam

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk, i0, i6, sacnt/" ", 0, 6, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, qupcas, waddsi, wadgtn, zipc, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   !  save original input attribute index
   lsaind = Saind

   IF (sacnt == 0) THEN
      !     get offset for attribute names on messfl, only on first call
      CALL zipi(MXSAT, i0, savind)
      CALL zipc(6 * MXSAT, blnk, savnam)
      done = 0
      !     get buffer of datasets containing attributes on message file
      CALL waddsi(Messfl, MAXDSN, dsncnt, dsnbuf, attind)
      IF (dsncnt > 0) THEN
         !        attributes found, continue
         sacnt = 0
         DO i = 1, dsncnt
            !           go through datasets containing attributes
            Saind = attind(1, i)
            Loop_2_1: DO
               !              get the next attribute name from the message file
               CALL wadgtn(Messfl, Saind, tmpnam)
               IF (lenstr(i6, tmpnam) > 0) THEN
                  !                 valid name, put in save buffer
                  sacnt = sacnt + 1
                  CALL chrchr(i6, tmpnam, savnam(1, sacnt))
                  savind(sacnt) = Saind
               END IF
               Saind = Saind + 1
               IF (Saind > attind(2, i)) EXIT Loop_2_1
            END DO Loop_2_1
         END DO

         !        start at original index
         Saind = lsaind
      ELSE
         !        attributes not found on message file
         Retcod = -110
      END IF
   END IF

   IF (Retcod == 0) THEN
      !     start search for attribute name
      !     determine index position to begin search
      i = 0
      Loop_1_3: DO
         i = i + 1
         IF (savind(i) == Saind) THEN
            !           number in index position I matches absolute index number
            Saind = i
            i = MXSAT
         END IF
         IF (i >= MXSAT) THEN
            !           convert to upper case for search
            CALL qupcas(i6, Safnam)
            !           init output attribute name
            CALL zipc(i6, blnk, Sanam)
            done = 0
            lsaind = Saind
            curind = Saind
            DO
               IF (curind <= sacnt) THEN
                  !                 check strings
                  k = 0
                  Loop_3_2: DO
                     k = k + 1
                     chk = 0
                     !               characters match or blank search name
                     IF (savnam(k, curind) == Safnam(k) .OR. Safnam(k) == blnk) chk = 1
                     IF (chk == 1) THEN
                        IF (k == i6) THEN
                           !                          sure unique match
                           Saind = curind
                           done = 1
                        ELSE
                           k1 = k + 1
                           IF (Safnam(k1) == blnk) THEN
                              !                             possible match
                              IF (Saind == lsaind) THEN
                                 !                                first match, save whole name
                                 CALL chrchr(i6, savnam(1, curind), Sanam)
                                 !                                save index
                                 Saind = curind
                              ELSE
                                 !                                conflict match
                                 Retcod = -112
                                 !                                done searching for this time
                                 ! through
                                 done = 1
                              END IF
                              !                             force exit from inner loop
                              k = 7
                           END IF
                        END IF
                     END IF
                     IF (chk/=1 .OR. k >= 6 .OR. done/=0) THEN
                        !             try next index
                        IF (done == 0) curind = curind + 1
                        EXIT Loop_3_2
                     END IF
                  END DO Loop_3_2
               ELSE
                  done = 1
               END IF
               IF (done/=0) THEN

                  !         no match was found (and searched past original index)
                  IF (Saind == lsaind .AND. curind > Saind .AND. lenstr(i6, Sanam) == 0) Retcod = &
                        -111

                  !                 convert index position back to absolute index number
                  Saind = savind(Saind)
                  EXIT Loop_1_3
               END IF
            END DO
         END IF
      END DO Loop_1_3
   END IF

END SUBROUTINE wdsafi


SUBROUTINE wdbsgx(Messfl, Sanam, Saind, Satyp, Salen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine gets information about search attribute from
   !  message file, returns 0 if name is not an attribute

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(1), DIMENSION(6), INTENT(IN) :: Sanam
   INTEGER, INTENT(INOUT) :: Saind
   INTEGER, INTENT(OUT) :: Satyp
   INTEGER, INTENT(OUT) :: Salen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - message file unit number
   !  SANAM  - name of search attribute
   !  SAIND  - search attribute index number
   !  SATYP  - type of attribute
   !  SALEN  - length of attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, retcod
   CHARACTER(1), DIMENSION(6) :: safnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, wdsafi, wdsagy

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 6
   CALL chrchr(i, Sanam, safnam)
   Saind = 1
   CALL wdsafi(Messfl, safnam, Saind, Sanam, retcod)
   IF (((Saind > 0 .AND. Saind < 37) .OR. Saind > 39) .AND. retcod == 0) THEN
      !     valid name, get rest of info
      CALL wdsagy(Messfl, Saind, Sanam, i, Satyp, Salen, i, i)
   ELSE
      !     bad name or help, done, all, fill other info with 0
      Salen = 0
      Satyp = 0
      !         bad name, set index to not found
      IF (retcod/=0) Saind = 0
   END IF

END SUBROUTINE wdbsgx


! SUBROUTINE wdfnds is unused by hspf90 and was moved to 'unused_by_hspf90/WDATRB.F90'


SUBROUTINE wdfnck(Dsntmp, Tibuff, Trbuff, Sacnt, Saind, Satyp, Sabeg, Saval, Salen, Saimin, &
      & Saimax, Sarmin, Sarmax, Sacond, Saor, Maxdsn, Nosa, Nomat, Nochk, Noadd, Dsn, &
      & Dsncnt, Dsbful)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  checks datasets for match of specified search attributes
   !  This is a non-interactive version of PRWFCK.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dsntmp
   INTEGER(KIND=INT32), DIMENSION(512), INTENT(IN) :: Tibuff
   REAL, INTENT(IN), DIMENSION(512) :: Trbuff
   INTEGER, INTENT(IN) :: Sacnt
   INTEGER, DIMENSION(*), INTENT(IN) :: Saind
   INTEGER, INTENT(IN), DIMENSION(*) :: Satyp
   INTEGER, INTENT(IN), DIMENSION(*) :: Sabeg
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(30) :: Saval
   INTEGER, INTENT(IN), DIMENSION(*) :: Salen
   INTEGER, INTENT(IN), DIMENSION(*) :: Saimin
   INTEGER, INTENT(IN), DIMENSION(*) :: Saimax
   REAL, INTENT(IN), DIMENSION(*) :: Sarmin
   REAL, INTENT(IN), DIMENSION(*) :: Sarmax
   INTEGER, INTENT(IN), DIMENSION(*) :: Sacond
   INTEGER, INTENT(IN), DIMENSION(*) :: Saor
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER, INTENT(INOUT) :: Nosa
   INTEGER, INTENT(INOUT) :: Nomat
   INTEGER, INTENT(INOUT) :: Nochk
   INTEGER, INTENT(INOUT) :: Noadd
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(OUT) :: Dsbful

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DSNTMP - current dsn being checked
   !  TIBUFF - integer version of current label
   !  TRBUFF - real version of current label
   !  SACNT  - number of search attributes to be considered
   !  SAIND  - array of search attribute index numbers
   !  SATYP  - array of search attribute type indicators
   !  1 - integer number
   !  2 - real number
   !  3 - alphanumeric character
   !  SABEG  - array of beginning positions in value arrays
   !  SAVAL  - array of character values
   !  SALEN  - array of search attribute lengths
   !  SAIMIN - array of minimum acceptable values, integer attributes
   !  SAIMAX - array of maximum acceptable values, integer attributes
   !  SARMIN - array of minimum acceptable values, real attributes
   !  SARMAX - array of maximum acceptable values, real attributes
   !  SACOND - array of condition values,
   !  1 - true
   !  2 - false
   !  SAOR   - array of or condition values
   !  MAXDSN - maximum number of dataset numbers
   !  NOSA   - num dsn missing attributes
   !  NOMAT  - num dsn not matching
   !  NOCHK  - num dsn checked
   !  NOADD  - num dsn added to buffer
   !  DSN    - array of dataset numbers
   !  DSNCNT - count of dataset numbers in DSN
   !  DSBFUL - indicator flag for full DSN array
   !  0 - no
   !  1 - yes

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dsadd, i, itmp, j, k, samat, saorfg, saorix, sapos
   REAL :: rtmp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Dsbful = 0
   saorix = 1
   IF (Sacnt/=0) THEN
      !     check individual attributes
      saorfg = 1
      i = 0
      50 samat = 1
      Loop_1_1: DO
         i = i + 1
         sapos = wdsasv(Saind(i), Tibuff)
         IF (sapos > 0) THEN
            !           attribute present, check value
            SELECT CASE (Satyp(i))
            CASE (1)
            CASE (2)
               !              real
               rtmp = Trbuff(sapos)
               IF (rtmp < Sarmin(i) .OR. rtmp > Sarmax(i)) samat = 0
               GOTO 60
            CASE (3)
               !              character
               k = Sabeg(i)
               j = 0
               DO
                  j = j + 1
                  !                   not a match
                  IF (Tibuff(sapos + j - 1)/=Saval(k)) samat = 0
                  k = k + 1
                  IF (j >= (Salen(i) / 4) .OR. samat/=1) GOTO 60
               END DO
            END SELECT
            !           integer
            itmp = Tibuff(sapos)
            IF (itmp < Saimin(i) .OR. itmp > Saimax(i)) samat = 0
            60 IF (Sacond(i) == 2) THEN
               !              use not true condition
               IF (samat == 0) THEN
                  samat = 1
               ELSE
                  samat = 0
               END IF
            END IF
         ELSE
            samat = 0
            !           only count missing attribute if on last 'or'
            !               count it
            IF (Saor(saorix) == Sacnt) Nosa = Nosa + 1
         END IF
         IF (samat/=1 .OR. i >= Saor(saorix)) THEN
            !           maybe we will make it on an 'or' condition
            IF (Saor(saorix) >= Sacnt) THEN
               !              no or
               saorfg = 0
            ELSE
               !              or case, point to correct attribute
               i = Saor(saorix)
               saorix = saorix + 1
            END IF
            IF (samat == 0 .AND. saorfg/=0) GOTO 50
            IF (samat == 0) Nomat = Nomat + 1
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !     no search criteria, all match
      samat = 1
   END IF

   IF (samat == 1) THEN
      !     add dsn to buffer if not there
      dsadd = 1
      DO i = 1, Dsncnt
         !           already there
         IF (Dsn(i) == Dsntmp) dsadd = 0
      END DO

      IF (dsadd/=1) THEN
         !        didnt add it
         Noadd = Noadd + 1
      ELSE IF (Dsncnt < Maxdsn) THEN
         !        add new dataset
         Dsncnt = Dsncnt + 1
         Dsn(Dsncnt) = Dsntmp
      ELSE
         !        buffer full
         Dsbful = 1
      END IF
   END IF

   Nochk = Nochk + 1

END SUBROUTINE wdfnck


! SUBROUTINE wdvrsn is unused by hspf90 and was moved to 'unused_by_hspf90/WDATRB.F90'
