!

SUBROUTINE wdbcrl(Wdmsfl, Dsn, Dstype, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  add a label to a wdmsfl

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Dstype
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number to add
   !  DSTYPE - type of data set, 1- timeseries, 2-table, ...
   !  RETCOD - return code,
   !  0 - label added
   !  -71 - data set already exists

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ldsn, lwdmfl, psa, rrec

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdlbad, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  adjust wdm and dsn as needed
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
   CALL wddsck(lwdmfl, ldsn, rrec, Retcod)

   IF (Retcod == -81) THEN
      !     data set does not exist, add the label
      CALL wdlbad(lwdmfl, ldsn, Dstype, psa)
      Retcod = 0
   ELSE
      !     data set already exists, can not add a label
      Retcod = -71
   END IF

END SUBROUTINE wdbcrl


SUBROUTINE wdbsgc(Wdmsfl, Dsn, Saind, Salen, Saval, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  gets values of character search attribute for a dsn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Saind
   INTEGER, INTENT(IN) :: Salen
   CHARACTER(1), INTENT(OUT), DIMENSION(Salen) :: Saval
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number to add
   !  SAIND  - index number of attribute
   !  SALEN  - length of attribute
   !  SAVAL  - value of attribute
   !  RETCOD - return code,
   !  0 - attribute value returned
   !  -81 - data set does not exist
   !  -107 - attribute not present on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: c4dum
   INTEGER :: i, j, k, ldsn, lwdmfl, rind, rrec, sapos

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdsafl, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  adjust wdm and dsn as needed
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
   CALL wddsck(lwdmfl, ldsn, rrec, Retcod)
   IF (Retcod == 0) THEN
      !     data set exists, get position within buffer
      rind = wdrcgo(lwdmfl, rrec)
      !     get starting position for search attribute
      CALL wdsafl(Saind, WIbuff(1, rind), sapos, Retcod)
      IF (Retcod == 0) THEN
         j = sapos
         DO i = 1, Salen, 4
            WRITE(c4dum, 99002) WIbuff(j, rind)

            !           + + + OUTPUT FORMATS + + +
            99002 FORMAT(a4)
            READ(c4dum, 99001)(Saval(k), k = i, i + 3)

            !           + + + INPUT FORMATS + + +
            99001 FORMAT(4A1)
            j = j + 1
         END DO
      END IF
   END IF
   IF (Retcod/=0) THEN
      !     no value found, return blanks
      DO i = 1, Salen
         Saval(i) = " "
      END DO
   END IF

END SUBROUTINE wdbsgc


SUBROUTINE wdbsgi(Wdmsfl, Dsn, Saind, Salen, Saval, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  gets the values of integer search attribute for a dsn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Saind
   INTEGER, INTENT(IN) :: Salen
   INTEGER, INTENT(OUT), DIMENSION(Salen) :: Saval
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number to add
   !  SAIND  - index number of attribute
   !  SALEN  - length of attribute
   !  SAVAL  - value of attribute
   !  RETCOD - return code,
   !  0 - attribute value returned
   !  -81 - data set does not exist
   !  -107 - attribute not present on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, ldsn, lwdmfl, rind, rrec, sapos

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdsafl, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  adjust wdm and dsn as needed
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
   CALL wddsck(lwdmfl, ldsn, rrec, Retcod)
   IF (Retcod == 0) THEN
      !     data set exists, get position within buffer
      rind = wdrcgo(lwdmfl, rrec)
      !     get starting position for search attribute
      CALL wdsafl(Saind, WIbuff(1, rind), sapos, Retcod)
      IF (Retcod == 0) THEN
         !        get the value
         DO i = 1, Salen
            j = sapos + i - 1
            Saval(i) = WIbuff(j, rind)
         END DO
      END IF
   END IF
   IF (Retcod/=0) THEN
      !     no value found, return dummy value
      DO i = 1, Salen
         Saval(i) = -999
      END DO
   END IF

END SUBROUTINE wdbsgi


SUBROUTINE wdbsgr(Wdmsfl, Dsn, Saind, Salen, Saval, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values of real search attribute for a data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Saind
   INTEGER, INTENT(IN) :: Salen
   REAL, INTENT(OUT), DIMENSION(Salen) :: Saval
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number to add
   !  SAIND  - index number of attribute
   !  SALEN  - length of attribute
   !  SAVAL  - value of attribute
   !  RETCOD - return code
   !  0 - attribute value returned
   !  -81 - data set does not exist
   !  -107 - attribute not present on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, ldsn, lwdmfl, rind, rrec, sapos

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdsafl, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  adjust wdm and dsn as needed
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
   CALL wddsck(lwdmfl, ldsn, rrec, Retcod)
   IF (Retcod == 0) THEN
      !     data set exists, get position within buffer
      rind = wdrcgo(lwdmfl, rrec)
      !     get starting position for search attribute
      CALL wdsafl(Saind, WIbuff(1, rind), sapos, Retcod)
      IF (Retcod == 0) THEN
         !        get the value
         DO i = 1, Salen
            j = sapos + i - 1
            Saval(i) = WRbuff(j, rind)
         END DO
      END IF
   END IF
   IF (Retcod/=0) THEN
      !     no value found, return dummy value
      DO i = 1, Salen
         Saval(i) = -999.0
      END DO
   END IF

END SUBROUTINE wdbsgr


SUBROUTINE wddsrn(Wdmsfl, Odsn, Ndsn, Retcod)
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to renumber data sets with no user interaction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Odsn
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  ODSN   - old data-set number
   !  NDSN   - new data-set number
   !  RETCOD - return code
   !  0 - renumber successfully completed
   !  -72 - old data set does not exist
   !  -73 - new data set already exists

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstype, i, nrec, nxdsn, orec, prdsn, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdfdup, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  does old data set exist?
   CALL wddsck(Wdmsfl, Odsn, orec, Retcod)
   IF (Retcod == 0) THEN
      !     old exists, does new data set exist?
      CALL wddsck(Wdmsfl, Ndsn, nrec, Retcod)
      IF (Retcod == 0) THEN
         !        it does, can't renumber
         Retcod = -73
      ELSE
         !        it does not, reset return code
         Retcod = 0
      END IF
   ELSE
      !     no old data set
      Retcod = -72
   END IF
   IF (Retcod == 0) THEN
      !     old data set exists, new data set does not
      rind = wdrcgo(Wdmsfl, orec)
      i = 5
      WIbuff(i, rind) = Ndsn
      CALL wdrcup(Wdmsfl, rind)
      i = 6
      dstype = WIbuff(i, rind)
      i = 1
      prdsn = WIbuff(i, rind)
      i = 2
      nxdsn = WIbuff(i, rind)
      !     update directory records, delete old entry
      i = 0
      CALL wdfdup(Wdmsfl, Odsn, i)
      !     add new entry
      CALL wdfdup(Wdmsfl, Ndsn, orec)
      !     update data set chain
      IF (nxdsn > 0) THEN
         !        update next data set's back pointer
         CALL wddsck(Wdmsfl, nxdsn, rrec, Retcod)
         rind = wdrcgo(Wdmsfl, rrec)
         WIbuff(1, rind) = Ndsn
         CALL wdrcup(Wdmsfl, rind)
      END IF
      IF (prdsn > 0) THEN
         !        update previous data-set next pointer
         CALL wddsck(Wdmsfl, prdsn, rrec, Retcod)
         rind = wdrcgo(Wdmsfl, rrec)
         i = 2
         WIbuff(i, rind) = Ndsn
         CALL wdrcup(Wdmsfl, rind)
      ELSE
         !        update file label record chain DSN
         rrec = 1
         rind = wdrcgo(Wdmsfl, rrec)
         i = PTsnum + (dstype - 1) * 2 + 1
         WIbuff(i, rind) = Ndsn
         CALL wdrcup(Wdmsfl, rind)
      END IF
   END IF

END SUBROUTINE wddsrn


SUBROUTINE wddscl(Owdmfl, Odsn, Nwdmfl, Ndsn, Ntype, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  copies an old data-set label into a new data-set label

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Owdmfl
   INTEGER, INTENT(IN) :: Odsn
   INTEGER, INTENT(IN) :: Nwdmfl
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER, INTENT(IN) :: Ntype
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  OWDMFL - old watershed data management file unit number
   !  ODSN   - old data-set number
   !  NWDMFL - new watershed data management file unit number
   !  NDSN   - new data-set number
   !  NTYPE  - new data-set type, 0 - same as old,
   !  1 - timeseries, 2-table, etc.
   !  RETCOD - return code
   !  0 - copy complete
   !  -61 - old data set doesn't exist
   !  -62 - new data set already exists
   !  -63 - data-set type out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstype, i, nfrec, nind, ofrec, oind, pdat, prnrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl, wdrcgo, wdrcgx

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdcrdt, wddsck, wdfcup, wdfdup, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  write(99,*) 'WDDSCL:',OWDMFL,ODSN,NWDMFL,NDSN,NTYPE
   Retcod = 0
   !  check for old data set
   CALL wddsck(Owdmfl, Odsn, ofrec, Retcod)
   IF (ofrec == 0) THEN
      !     old data set does not exist
      Retcod = -61
   ELSE IF (Ntype < 0 .OR. Ntype > 9) THEN
      !     bad dataset type
      Retcod = -63
   ELSE
      !     check for new data set
      CALL wddsck(Nwdmfl, Ndsn, nfrec, Retcod)
      IF (nfrec > 0) THEN
         !        new data set already exists
         Retcod = -62
      ELSE
         !        ok to copy
         Retcod = 0
      END IF
   END IF

   IF (Retcod == 0) THEN
      !     ok to copy
      oind = wdrcgo(Owdmfl, ofrec)
      !     type of data set
      IF (Ntype == 0) THEN
         !        use old data set type
         dstype = WIbuff(6, oind)
      ELSE
         !        new data set type specified
         dstype = Ntype
      END IF
      !     where data pointers start
      pdat = WIbuff(11, oind)
      !     get a new record with no pointers
      prnrec = 0
      i = 0
      nind = wdrcgx(Nwdmfl, i, prnrec)
      prnrec = REcno(nind)
      !     write(99,*) '  oind,nind,ofrec,prnrec,dstype:',
      !     1                 OIND,NIND,OFREC,PRNREC,DSTYPE
      !     fill in new dsn
      WIbuff(5, nind) = Ndsn
      !     fill in new data set type
      WIbuff(6, nind) = dstype
      !     update new record
      CALL wdrcup(Nwdmfl, nind)
      !     add new dsn to directories
      !     first data set directory
      CALL wdfdup(Nwdmfl, Ndsn, prnrec)
      !     next pointer in file def rec and dsn pointers
      i = 1
      CALL wdfcup(Nwdmfl, dstype, Ndsn, i)

      !     be sure old label is still in memory
      oind = wdrcgo(Owdmfl, ofrec)
      !     be sure old label is still in memory
      nind = wdrcgo(Nwdmfl, prnrec)
      !     write(99,*) '  oind,rec,nind,rec:',OIND,RECNO(OIND),
      !     1                                     NIND,RECNO(NIND)

      !     dont copy data pointers
      !     copy information from old record
      DO i = 7, pdat - 1
         WIbuff(i, nind) = WIbuff(i, oind)
      END DO
      !     update free data space pointer to first data value pos
      WIbuff(pdat + 1, nind) = wdptcl(REcno(nind), WIbuff(12, oind))
      !     update the new record
      CALL wdrcup(Nwdmfl, nind)
      !     write(99,*) '  nwdmfl,nind:',NWDMFL,NIND
      !     set dataset creation date attribute
      CALL wdcrdt(Nwdmfl, Ndsn)
   END IF

END SUBROUTINE wddscl


SUBROUTINE wdlbad(Wdmsfl, Dsn, Dstype, Psa)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  ** not normally called by applications, use WDBCRL **
   !  add a new data set label, but no search attributes or data,
   !  use default label sizing

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Dstype
   INTEGER, INTENT(OUT) :: Psa

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DSTYPE - type of data set
   !  PSA    - pointer to search attribute space

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ndn, ndp, nsa, nsasp, nup

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdlbax

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ndn = 1
   nup = 1
   nsa = 35
   nsasp = 70
   ndp = 100

   CALL wdlbax(Wdmsfl, Dsn, Dstype, ndn, nup, nsa, nsasp, ndp, Psa)

END SUBROUTINE wdlbad
