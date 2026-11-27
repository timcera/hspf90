!

SUBROUTINE wddsdl(wdmsfl, dsn, retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to delete a data set from the WDMSFL with no user interaction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - dataser number to be deleted
   !  RETCOD - return code
   !  0 - data set successfully deleted
   !  -81 - data set does not exist

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstype, i, orec, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcdl, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdfcup, wdfdup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  WRITE(99,*) "WDMESS:WDDSDL:ENTRY:",WDMSFL,DSN,RETCOD

   CALL wddsck(wdmsfl, dsn, rrec, retcod)
   !  WRITE(99,*) "WDMESS:WDDSDL:AFCHK:",WDMSFL,DSN,RETCOD,RREC
   IF (retcod == 0) THEN
      !     what dsn type?
      rind = wdrcgo(wdmsfl, rrec)
      i = 6
      dstype = wibuff(i, rind)
      !     WRITE(99,*) "WDMESS:WDDSDL:DSTYP:",RIND,DSTYPE
      !     fix pointers to other data sets
      i = 2
      CALL wdfcup(wdmsfl, dstype, dsn, i)
      !     WRITE(99,*) "WDMESS:WDDSDL:PTRFX"
      !     CALL FLUSH(99)
      !     delete directory entry
      i = 0
      CALL wdfdup(wdmsfl, dsn, i)
      loop_1_1: DO
         !        WRITE(99,*) "WDMESS:WDDSDL:DIRDL"
         !        CALL FLUSH(99)
         !        delete actual data set records
         orec = rrec
         rrec = wdrcdl(wdmsfl, orec)
         !        WRITE(99,*) "WDMESS:WDDSDL:RECDL:",OREC,RREC
         !        CALL FLUSH(99)
         IF (rrec <= 0) EXIT loop_1_1
      END DO loop_1_1
   END IF

END SUBROUTINE wddsdl


SUBROUTINE wdsasp(saind, salen, satyp, tibuff, psaval, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  adds space for search attribute on a dsn label if not present on it

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: saind
   INTEGER, INTENT(IN) :: salen
   INTEGER, INTENT(IN) :: satyp
   INTEGER, INTENT(INOUT), DIMENSION(512) :: tibuff
   INTEGER, INTENT(INOUT) :: psaval
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SAIND  - index number of search attribute to look for
   !  SALEN  - length of search attribute
   !  SATYP  - type of search attribute
   !  TIBUFF - array containing data-set label
   !  PSAVAL - pointer to search attribute information if available
   !  RETCOD - flag indicating status of search attribute locate
   !  0 - attribute space added
   !  -102 - attribute already on label
   !  -103 - no space for this attribute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: psa, sacnt, sanmx, sasmx, sastr, tsalen

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + HISTORY + + +
   !  08/30/94  kmf  added code for case where no space for index (-103)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   retcod = 0
   tsalen = salen
   !       character attribute, adjust size from characters to words
   IF (satyp == 3) tsalen = tsalen / 4

   psaval = wdsasv(saind, tibuff)
   IF (psaval > 0) THEN
      !     attribute already on label
      retcod = -102
   ELSE
      !     not there yet, try to add it
      !     get pointer to search attribute start
      psa = tibuff(10)
      !     current number of search attributes
      sacnt = tibuff(psa) + 1
      !     max number of search attributes allowed
      sanmx = (tibuff(psa + 1) - psa - 2) / 2
      !     last space to put search attributes in
      sasmx = tibuff(11) - 1
      IF (sacnt <= sanmx) THEN
         !        space available for index, now check for space for value
         sastr = psa + (sacnt * 2)
         psaval = tibuff(sastr - 1)
         IF (sacnt > 1) THEN
            loop_1_1: DO
               !              look for free space after last attribute
               psaval = psaval + 1
               IF (tibuff(psaval) == -999) EXIT loop_1_1
            END DO loop_1_1
         END IF
         !        check to see that enough space available
         IF (psaval + tsalen > sasmx) THEN
            !           oops, it wont fit
            psaval = 0
            retcod = -103
         ELSE
            !           update the label values
            tibuff(psa) = sacnt
            tibuff(sastr) = saind
            tibuff(sastr + 1) = psaval
         END IF
      ELSE
         !        no space for index for attribute
         retcod = -103
      END IF
   END IF

END SUBROUTINE wdsasp


FUNCTION wddtfg(drec, tibuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines if data is present in a WDMS data set,
   !  returns 1 for yes, 0 for no

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: drec
   INTEGER, INTENT(IN), DIMENSION(512) :: tibuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DREC   - label record number
   !  TIBUFF - array containing data-set label information

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: datflg, pdat, pdatv, poff, prec, tdfree

   !  + + + FUNCTIONS + + +
   INTEGER :: wddtfg

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   pdat = tibuff(11)
   pdatv = tibuff(12)
   tdfree = tibuff(pdat + 1)
   CALL wdptsp(tdfree, prec, poff)
   IF (prec == drec .AND. poff == pdatv) THEN
      !     no data present on dataset
      datflg = 0
   ELSE
      !     free space not first possible space, data is present
      datflg = 1
   END IF

   wddtfg = datflg

END FUNCTION wddtfg


SUBROUTINE wdfdup(wdmsfl, dsn, dsfrec)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  updates a WDMS file directory record,
   !  adds value if DSFREC> 0, deletes if DSFREC<=0

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: dsfrec

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DSFREC - data-set first record number, <0 for delete

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delflg, dind, drec, i, opt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wddrrc, wdrcdl, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   opt = 1
   drec = wddrrc(wdmsfl, dsn, opt)
   dind = wdrcgo(wdmsfl, drec)
   i = mod(dsn, 500) + 4
   !       last position, not first
   IF (i == 4) i = 504
   delflg = 0
   IF (dsfrec > 0) THEN
      !     add this data set
      wibuff(i, dind) = dsfrec
      wibuff(512, dind) = wibuff(512, dind) + 1
   ELSE
      !     delete this data set
      wibuff(i, dind) = 0
      wibuff(512, dind) = wibuff(512, dind) - 1
      IF (wibuff(512, dind) == 0) THEN
         !        delete directory record, no more data sets in it
         i = wdrcdl(wdmsfl, recno(dind))
         !        update file def record, delete the reference to this record
         opt = 2
         i = wddrrc(wdmsfl, dsn, opt)
         delflg = 1
      END IF
   END IF
   !       update the changed directory record
   IF (delflg == 0) CALL wdrcup(wdmsfl, dind)

END SUBROUTINE wdfdup


SUBROUTINE wdfcup(wdmsfl, dstype, dsn, opt)
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  updates file defintions record data set counters and
   !  pointers, also prev and next record pointers in dsn recs are
   !  updated.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dstype
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: opt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSTYPE - type of DSN
   !  DSN    - data set number
   !  OPT    - option, 1=add, 2= delete DSN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cdsn, nxdsn, ofdsn, pcnt, pfdsn, prdsn, retcod, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  bring file definition record into memory
   rrec = 1
   rind = wdrcgo(wdmsfl, rrec)
   !  calculate pointers within file definition record
   pcnt = ptsnum + (dstype - 1) * 2
   pfdsn = pcnt + 1
   !  save old first dsn
   ofdsn = wibuff(pfdsn, rind)

   IF (opt == 1) THEN
      !     add a dsn
      !     update first dsn
      wibuff(pfdsn, rind) = dsn
      !     update count of data sets
      wibuff(pcnt, rind) = wibuff(pcnt, rind) + 1
      !     write out updated file def record
      CALL wdrcup(wdmsfl, rind)
      !     update pointers in old first dsn if it exists
      IF (ofdsn > 0) THEN
         !        it does exist
         CALL wddsck(wdmsfl, ofdsn, rrec, retcod)
         rind = wdrcgo(wdmsfl, rrec)
         wibuff(1, rind) = dsn
         CALL wdrcup(wdmsfl, rind)
      END IF
      !     update pointers in new first dsn
      CALL wddsck(wdmsfl, dsn, rrec, retcod)
      rind = wdrcgo(wdmsfl, rrec)
      wibuff(2, rind) = ofdsn
      CALL wdrcup(wdmsfl, rind)
   ELSE
      !     delete a dsn
      cdsn = ofdsn
      loop_1_1: DO
         CALL wddsck(wdmsfl, cdsn, rrec, retcod)
         rind = wdrcgo(wdmsfl, rrec)
         nxdsn = wibuff(2, rind)
         IF (cdsn == dsn) THEN
            !           this is the data set to delete
            prdsn = wibuff(1, rind)
            !             update old first dsn, it is being deleted
            IF (dsn == ofdsn) ofdsn = nxdsn
            IF (nxdsn > 0) THEN
               !              update back pointer in next record
               CALL wddsck(wdmsfl, nxdsn, rrec, retcod)
               rind = wdrcgo(wdmsfl, rrec)
               wibuff(1, rind) = prdsn
               CALL wdrcup(wdmsfl, rind)
            END IF
            IF (prdsn > 0) THEN
               !              update forward pointer in prev record
               CALL wddsck(wdmsfl, prdsn, rrec, retcod)
               rind = wdrcgo(wdmsfl, rrec)
               wibuff(2, rind) = nxdsn
               CALL wdrcup(wdmsfl, rind)
            END IF
         ELSE
            !           have not found the right dsn yet, get ready to try next one
            cdsn = nxdsn
         END IF
         IF (cdsn == dsn .OR. cdsn <= 0) THEN
            !           update counter in first record
            rrec = 1
            rind = wdrcgo(wdmsfl, rrec)
            wibuff(pcnt, rind) = wibuff(pcnt, rind) - 1
            !           update first dsn
            wibuff(pfdsn, rind) = ofdsn
            CALL wdrcup(wdmsfl, rind)
            EXIT loop_1_1
         END IF
      END DO loop_1_1
   END IF

END SUBROUTINE wdfcup


FUNCTION wdrcdl(wdmsfl, drec)
   USE hspf_wdm_file_location_state, ONLY: &
         pfrrec
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  deletes a record in the WDMSFL and updates pointers as required

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: drec

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DREC   - record to delete

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: frerec, i, prbkrc, prnxrc, retcod, rind, rrec, scbkrc, scnxrc

   !  + + + FUNCTIONS + + +
   INTEGER :: wdrcdl
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get pointers for record to delete
   rind = wdrcgo(wdmsfl, drec)
   prbkrc = wibuff(1, rind)
   prnxrc = wibuff(2, rind)
   scbkrc = wibuff(3, rind)
   scnxrc = wibuff(4, rind)
   IF (prbkrc > 0) THEN
      !     a primary backward pointer exists, update that rec
      CALL wddsck(wdmsfl, prbkrc, rrec, retcod)
      rind = wdrcgo(wdmsfl, rrec)
      wibuff(2, rind) = prnxrc
      CALL wdrcup(wdmsfl, rind)
   END IF
   IF (prnxrc > 0) THEN
      !     a primary forward pointer exists, update that rec
      CALL wddsck(wdmsfl, prnxrc, rrec, retcod)
      rind = wdrcgo(wdmsfl, rrec)
      wibuff(1, rind) = prbkrc
      CALL wdrcup(wdmsfl, rind)
   END IF
   IF (scbkrc > 0) THEN
      !     a secondary backward pointer exists, update that rec
      rind = wdrcgo(wdmsfl, scbkrc)
      wibuff(4, rind) = scnxrc
      CALL wdrcup(wdmsfl, rind)
   END IF
   IF (scnxrc > 0) THEN
      !     a secondary forward pointer exists, update that rec
      rind = wdrcgo(wdmsfl, scnxrc)
      wibuff(3, rind) = scbkrc
      CALL wdrcup(wdmsfl, rind)
   END IF

   !  get directory record
   rrec = 1
   rind = wdrcgo(wdmsfl, rrec)

   !  determine current free record
   frerec = wibuff(pfrrec, rind)

   !  initialize current record with 0 and free rec pointer
   rind = wdrcgo(wdmsfl, drec)
   DO i = 1, 512
      wibuff(i, rind) = 0
   END DO
   wibuff(2, rind) = frerec
   !  update current record
   CALL wdrcup(wdmsfl, rind)
   !  update free record
   rind = wdrcgo(wdmsfl, rrec)
   wibuff(pfrrec, rind) = drec
   CALL wdrcup(wdmsfl, rind)

   wdrcdl = scnxrc

END FUNCTION wdrcdl


SUBROUTINE wdlbax(wdmsfl, dsn, dstype, ndn, nup, nsa, nsasp, ndp, psa)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  add a new data-set label, but no search attributes or data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: dstype
   INTEGER, INTENT(IN) :: ndn
   INTEGER, INTENT(IN) :: nup
   INTEGER, INTENT(IN) :: nsa
   INTEGER, INTENT(IN) :: nsasp
   INTEGER, INTENT(IN) :: ndp
   INTEGER, INTENT(INOUT) :: psa

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DSTYPE - type of data set
   !  NDN    - number of down pointers
   !  NUP    - number of up pointers
   !  NSA    - number of search attributes
   !  NSASP  - amount of search attribute space
   !  NDP    - number of data pointers
   !  PSA    - pointer to search attribute space

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, nind, pdat, pdatv, pdp, prnrec, psastr, pup

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl, wdrcgo, wdrcgx

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdcrdt, wdfcup, wdfdup, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get a record to put label on
   i = 0
   prnrec = 0
   nind = wdrcgx(wdmsfl, i, prnrec)
   prnrec = recno(nind)
   !  fill in new data-set number
   wibuff(5, nind) = dsn
   !  fill in new data-set type
   wibuff(6, nind) = dstype
   !  update new record
   CALL wdrcup(wdmsfl, nind)
   !  add new data set to directories
   !  first, the data set directory
   CALL wdfdup(wdmsfl, dsn, prnrec)
   !  next pointer in file def rec and dsn pointers
   i = 1
   CALL wdfcup(wdmsfl, dstype, dsn, i)

   !  get NIND again since RECNO array may have changed
   nind = wdrcgo(wdmsfl, prnrec)

   !  reserve position 7 for future use
   wibuff(7, nind) = 0
   !  set down position pointer
   pdp = 13
   wibuff(8, nind) = pdp
   !  set up position pointer
   pup = pdp + 1 + ndn
   wibuff(9, nind) = pup

   !  set search attribute position pointer
   psa = pup + 1 + nup
   wibuff(10, nind) = psa
   !  set search attribute start value pointer
   psastr = psa + 2 + (2 * nsa)
   wibuff(psa + 1, nind) = psastr
   !  fill in undefined search attribute values
   DO i = psastr, psastr + nsasp - 1
      wibuff(i, nind) = -999
   END DO

   !  set data group position pointer
   pdat = psastr + nsasp
   wibuff(11, nind) = pdat

   !  set data group pointer counter
   wibuff(pdat, nind) = 0

   !  set data position pointer
   pdatv = pdat + 2 + ndp
   wibuff(12, nind) = pdatv

   !  pointer to first free data position
   wibuff(pdat + 1, nind) = wdptcl(recno(nind), pdatv)

   !  update new data-set label
   CALL wdrcup(wdmsfl, nind)

   !  set dataset creation date attribute
   CALL wdcrdt(wdmsfl, dsn)

END SUBROUTINE wdlbax


SUBROUTINE wdgtat(wdmsfl, dsn, sapos, saind, saval)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  retrieve search attributes by position in label

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: sapos
   INTEGER, INTENT(OUT) :: saind
   INTEGER, INTENT(OUT), DIMENSION(256) :: saval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  SAPOS  - search attribute position
   !  SAIND  - search attribute id
   !  SAVAL  - search attribute value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, psa, psapos, psastr, retcod, rind, rrec, sacnt, salen

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wddsck(wdmsfl, dsn, rrec, retcod)
   IF (retcod == 0) THEN
      !     what dsn type?
      rind = wdrcgo(wdmsfl, rrec)
      i = 10
      psa = wibuff(i, rind)
      sacnt = wibuff(psa, rind)
      psastr = wibuff(psa + 1, rind)
      psapos = psa + (2 * sapos)
      IF (sapos < sacnt) THEN
         salen = wibuff(psapos + 3, rind) - wibuff(psapos + 1, rind)
      ELSE IF (sapos == sacnt) THEN
         salen = wibuff(11, rind) - wibuff(psapos + 1, rind)
      ELSE
         salen = 0
      END IF
      IF (sapos == 1) THEN
         !        WRITE(*,*) SACNT, PSASTR,PSAPOS
      END IF
      IF (salen > 0) THEN
         saind = wibuff(psapos, rind)
         j = wibuff(psapos + 1, rind) - 1
         DO i = 1, salen
            saval(i) = wibuff(i + j, rind)
            IF (i == 1) THEN
               !              WRITE(*,*) SAPOS,SALEN,SAIND,J,SAVAL(I)
            END IF
         END DO
      ELSE
         !        done
         saind = 0
      END IF
   ELSE
      saind = 0
   END IF

END SUBROUTINE wdgtat
