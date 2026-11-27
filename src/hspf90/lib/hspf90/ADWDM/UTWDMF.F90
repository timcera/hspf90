!     utwdmf.f 2.1 9/4/91

SUBROUTINE wmsqck(wdmsfl, dsn, gnum, qchk)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check to see if a group already exists in a data set on WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(OUT) :: qchk

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  GNUM   - group number being checked
   !  QCHK   - flag indicating existance,
   !       0 - data set does not exist or bad group number
   !       1 - group exists
   !     -81 - data set does not exist
   !     -82 - data set exists, but is not a message type data set
   !     -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstyp, idum, lind, lpos, lrec, mxgnum, pdat, pdatv, retcod

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dstyp = 9
   CALL wdschk(wdmsfl, dsn, dstyp, lrec, idum, retcod)

   IF (retcod == 0) THEN
      !     see if group exists
      lind = wdrcgo(wdmsfl, lrec)
      pdat = wibuff(11, lind)
      pdatv = wibuff(12, lind)
      mxgnum = pdatv - pdat - 2
      IF (gnum > 0 .AND. gnum <= mxgnum) THEN
         !        reasonable GNUM
         lpos = pdat + gnum + 1
         IF (wibuff(lpos, lind) == 0) THEN
            !           doesnt exist
            qchk = 0
         ELSE
            qchk = 1
         END IF
      ELSE
         !        bad GNUM, doesn't exist
         qchk = 0
      END IF
   ELSE
      qchk = retcod
   END IF

END SUBROUTINE wmsqck


SUBROUTINE wmsang(wdmsfl, dsn, gnum, lrec, drec, dpos, grcnt, pdat, pdatvl, retcod)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Check that data-set DSN exists and that there is space
   !  in the data set for a new group.  Determines pointers
   !  to start of new group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: lrec
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: grcnt
   INTEGER, INTENT(INOUT) :: pdat
   INTEGER, INTENT(OUT) :: pdatvl
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  GNUM   - group number in data set
   !  LREC   - first record number of DSN on WDM file (contains label)
   !  DREC   - record number on WDM file for start of group-number GNUM
   !  DPOS   - position on DREC for start of group-number GNUM
   !  GRCNT  - counter for number of groups on data set (including this group)
   !  PDAT   - pointer to the start of group pointers
   !  PDATVL - pointer to beginning of data for this group
   !  RETCOD - return code
   !       0 - group successfully added to data set
   !       1 - exists
   !      -3 - data set does not exist
   !     -22 - data set exists, but is not message data-set type
   !     -26 - no room for another group on data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dind, dstyp, idum, lind, mxngr, pdatv

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl, wdrcgo, wdrcgx

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   idum = 0
   retcod = 0
   dstyp = 9
   !  check existance
   CALL wdschk(wdmsfl, dsn, dstyp, lrec, grcnt, retcod)

   IF (retcod == 0) THEN
      !     space for another group
      lind = wdrcgo(wdmsfl, lrec)
      pdat = wibuff(11, lind)
      pdatv = wibuff(12, lind)
      mxngr = pdatv - pdat - 1
      IF (gnum > mxngr) retcod = -26
   END IF

   IF (retcod == 0) THEN
      !     ok to add the group to this data set
      pdatvl = wibuff(pdat + 1, lind)
      !     increment group count
      grcnt = grcnt + 1
      !     get start of data (record and position)
      CALL wdptsp(pdatvl, drec, dpos)
      dind = wdrcgo(wdmsfl, drec)
      IF (dpos == 0) THEN
         !        start the group on the next record,
         !        first reset record to current value
         drec = drec - 1
         dind = wdrcgx(wdmsfl, idum, drec)
         drec = recno(dind)
         dpos = 5
         pdatvl = wdptcl(drec, dpos)
      END IF
   END IF

END SUBROUTINE wmsang


SUBROUTINE wmsadi(wdmsfl, dsn, gnum, class, id, order, ilen, ibuff, inum, ival, iflg)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Add portion of group-number GNUM information to DSN.
   !  Will be called more than once to define a given group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: class
   INTEGER, INTENT(IN) :: id
   INTEGER, INTENT(IN) :: order
   INTEGER, INTENT(IN) :: ilen
   CHARACTER(1), INTENT(IN), DIMENSION(ilen) :: ibuff
   INTEGER, INTENT(IN) :: inum
   INTEGER, INTENT(IN), DIMENSION(inum) :: ival
   INTEGER, INTENT(IN) :: iflg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file,
   !           negative value indicates termination of group
   !           and updating of label
   !  GNUM   - group number being added
   !  CLASS  - class of information being added
   !     1 - 1-dimensional parameter
   !     2 - 2-dimensional parameter
   !     3 - text
   !     4 - menu
   !     5 - file
   !  ID     - id for portion of group being added
   !     examples:
   !     CLASS  ID  Description
   !       1     4  default value for parameter field
   !       4     6  help for menu screen
   !       5     3  status of file
   !  ORDER  - order of information being added
   !  ILEN   - length of input buffer (minimum of 1)
   !  IBUFF  - input buffer of character data to add
   !  INUM   - number of integer values to add (minimum of 1)
   !  IVAL   - input buffer of integer parameters to add
   !  IFLG   - flag indicating type of data being added
   !     0 - character data
   !     1 - integer data

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: adifg, bind, bpos, dind, dpos, drec, glen, ldsn, lgnum
   INTEGER, SAVE :: brec, grcnt, lid, lorder, lrec, pdat, pdatvl, tlen

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, ctlen, i, inew, lind, lpos, newpos, rdwrfg, retcod

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, wdptcl, wdrcgo, wmsbcv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA dpos, dind, drec, ldsn, lgnum, bind, bpos, glen, adifg/0, 0, 0, 0, 0, 0, 0, 0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxps, wdrcup, wmsang, wmspte

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rdwrfg = 2
   retcod = 0
   inew = 0

   IF (dsn < 0 .AND. adifg > 0) THEN
      !     end of group and some info was added, put 0 in for terminator
      CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
      wibuff(dpos, dind) = 0
      CALL wdrcup(wdmsfl, dind)
      !     new free data position
      CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
      newpos = wdptcl(drec, dpos)
      !     store new label info
      lind = wdrcgo(wdmsfl, lrec)
      wibuff(pdat, lind) = grcnt
      wibuff(pdat + 1, lind) = newpos
      lpos = pdat + gnum + 1
      wibuff(lpos, lind) = pdatvl
      CALL wdrcup(wdmsfl, lind)
      !     reinit flag indicating information has been added
      adifg = 0
      ldsn = dsn
   ELSE IF (dsn/=ldsn .OR. gnum/=lgnum) THEN
      !     new group
      inew = 1
      ldsn = dsn
      lgnum = gnum
      lid = -1
      lorder = -1
      !     set up and get parms for new group
      CALL wmsang(wdmsfl, dsn, gnum, lrec, drec, dpos, grcnt, pdat, pdatvl, retcod)
      !     update flag indicating information has been added
      adifg = 1
   END IF

   IF (retcod == 0 .AND. dsn > 0) THEN
      !     store this portion of group block control word
      IF (iflg == 0) THEN
         !        storing character data
         ctlen = lenstr(ilen, ibuff)
         !           blank line, leave blank characters
         IF (ctlen == 0) ctlen = 1
      ELSE
         !        storing integer parms, length of 4 for each value
         ctlen = (4 * inum) - 1
      END IF
      IF (lid == id .AND. lorder == order .AND. id/=23) THEN
         !        continuation of previous information (not HIDE info)
         tlen = tlen + ctlen + 1
      ELSE
         !        new portion of group, update length and block pos
         glen = 0
         tlen = ctlen + 1
         !           only skip to next free data position if continuing group
         IF (inew == 0) CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
         bpos = dpos
         brec = drec
         lid = id
         lorder = order
      END IF
      bind = wdrcgo(wdmsfl, brec)
      bcword = wmsbcv(class, id, order, tlen)
      wibuff(bpos, bind) = bcword
      CALL wdrcup(wdmsfl, bind)

      IF (iflg == 0) THEN
         !        buffer to store
         CALL wmspte(wdmsfl, ctlen, ibuff, drec, dpos, glen)
      ELSE
         !        store integer word(s)
         DO i = 1, inum
            CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
            wibuff(dpos, dind) = ival(i)
         END DO
         CALL wdrcup(wdmsfl, dind)
      END IF
   END IF

END SUBROUTINE wmsadi


SUBROUTINE wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the next data position on a WDM file.  If RDWRFG is 1 and
   !  a new record is needed, the next data record is brought into
   !  the WDM buffer of records.  If RDWRFG is 2 and a new record
   !  is needed, the current record is updated and the next free
   !  record is brought into the WDM buffer of records.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: rdwrfg
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: dind

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  RDWRFG - read/write flag (1- read, 2- write)
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record (both DREC and DIND)
   !  DIND   - index of record in WDM buffer of records

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: idum

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo, wdrcgx

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   idum = 0
   dind = wdrcgo(wdmsfl, drec)
   dpos = dpos + 1
   IF (dpos > 512) THEN
      !     next record
      IF (rdwrfg == 1) THEN
         !        reading, bring next record into buffer
         drec = wibuff(4, dind)
         dind = wdrcgo(wdmsfl, drec)
      ELSE
         !        writing, update current record, bring in new one
         CALL wdrcup(wdmsfl, dind)
         dind = wdrcgx(wdmsfl, idum, drec)
         drec = recno(dind)
      END IF
      dpos = 5
   END IF

END SUBROUTINE wdnxps


SUBROUTINE wdnxdv(wdmsfl, drec, dpos, dval)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Move to the next data position and return the
   !  integer equivalent of the data value.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(OUT) :: dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record (both DREC and DIND)
   !  DVAL   - data value on WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dind, rdwrfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxps

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rdwrfg = 1
   !  move to next data position
   CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)

   !  get the data value
   dval = wibuff(dpos, dind)

END SUBROUTINE wdnxdv


SUBROUTINE wdprps(wdmsfl, drec, dpos, dind)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the previous data position on a WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: dind

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record (both DREC and DIND)
   !  DIND   - index of record in WDM buffer of records

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dind = wdrcgo(wdmsfl, drec)
   dpos = dpos - 1
   IF (dpos < 5) THEN
      !     bring previous record into buffer
      drec = wibuff(3, dind)
      dind = wdrcgo(wdmsfl, drec)
      dpos = 512
   END IF

END SUBROUTINE wdprps


SUBROUTINE wmspte(wdmsfl, ctlen, ibuff, drec, dpos, glen)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Add one record of text to WDM file.  May be called more
   !  than once if text is multiple lines (e.g. help information).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: ctlen
   CHARACTER(1), INTENT(IN), DIMENSION(ctlen) :: ibuff
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: glen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  CTLEN  - text length being added this call (minimum of 1)
   !  IBUFF  - array of size CTLEN to be put on WDM file
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record
   !  GLEN   - counter to keep track of when to write to WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(4), SAVE :: ctxt4
   INTEGER, SAVE :: dind

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cflg, ilen, j, rdwrfg
   CHARACTER(1) :: cnull

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxps

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rdwrfg = 2
   cnull = char(0)

   IF (mod(glen, 4) == 0) THEN
      !     not continuing an old group with space in last pos
      cflg = 0
      ctxt4 = " "
   ELSE
      !     continue old group
      cflg = 1
   END IF

   ilen = 0
   loop_1_1: DO
      ilen = ilen + 1
      glen = glen + 1
      IF (ilen <= ctlen) THEN
         ctxt4(glen:glen) = ibuff(ilen)
      ELSE
         !        write null to terminate record
         ctxt4(glen:glen) = cnull
      END IF
      IF (mod(glen, 4) == 0) THEN
         !        time to put in buffer
         glen = 0
         !           get next data position
         IF (cflg == 0) CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
         cflg = 0
         READ(ctxt4, 99001) wibuff(dpos, dind)
         ctxt4 = " "
      END IF
      IF (ilen > ctlen) THEN

         j = mod(glen, 4)
         IF (j > 0) THEN
            !           characters left
            !         get next data position
            IF (cflg == 0) CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
            READ(ctxt4, 99001) wibuff(dpos, dind)
         END IF
         EXIT loop_1_1
      END IF
   END DO loop_1_1

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(a4)

END SUBROUTINE wmspte


SUBROUTINE wmsgte(wdmsfl, tlen, llen, drec, dpos, glen, mlen, olen, obuff, cont)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get one record of text off WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: tlen
   INTEGER, INTENT(IN) :: llen
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: glen
   INTEGER, INTENT(INOUT) :: mlen
   INTEGER, INTENT(INOUT) :: olen
   CHARACTER(1), INTENT(OUT), DIMENSION(llen) :: obuff
   INTEGER, INTENT(OUT) :: cont

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  TLEN   - total length of text (may be more than one record)
   !  LLEN   - maximum size of record to get
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record
   !  GLEN   - counter to keep track of when to read off WDM file
   !           should be initialized to 0 for first call
   !  MLEN   - number of characters retrieved so far (must be <= TLEN)
   !           should be initialized to 0 for first call
   !  OLEN   - actual size of record retreived
   !  OBUFF  - array of size LLEN containing OLEN characters retrieved
   !  CONT   - indicator flag for text
   !     0 - no more text available
   !     1 - more text available

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk, ctmp
   CHARACTER(4) :: ctxt4
   INTEGER :: dind, donfg, inull, itmp, rdwrfg

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxps, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   blnk = " "
   inull = 0
   olen = 0
   cont = 1
   donfg = 0
   rdwrfg = 1
   CALL zipc(llen, blnk, obuff)
   dind = wdrcgo(wdmsfl, drec)
   WRITE(ctxt4, 99001) wibuff(dpos, dind)
   loop_1_1: DO

      !     read until null character
      IF (mod(glen, 4) == 0) THEN
         !        read off WDM file (next position if already read some)
         CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
         !        read more text
         WRITE(ctxt4, 99001) wibuff(dpos, dind)
         glen = 0
      END IF
      glen = glen + 1
      mlen = mlen + 1
      ctmp = ctxt4(glen:glen)
      itmp = mod(ichar(ctmp), 128)
      IF (itmp == inull) THEN
         !        record terminator
         donfg = 1
      ELSE IF (olen < llen) THEN
         !        save character in output buffer
         olen = olen + 1
         obuff(olen) = ctmp
      END IF
      IF (mlen >= tlen) THEN
         !        end of group text
         cont = 0
         ctxt4 = " "
         donfg = 1
      END IF
      IF (donfg/=0) EXIT loop_1_1
   END DO loop_1_1

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(a4)

END SUBROUTINE wmsgte


SUBROUTINE wmsbtr(wdmsfl, nrec, drec, dpos, mlen, glen, topfg)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Back up NREC text records in a text group and reset the
   !  pointers for that record.  Usually used in conjunction
   !  with WMSGTE for reviewing text in a scrolling window.
   !  Input values of GLEN and MLEN are set by previous call
   !  to WMSGTE.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: nrec
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: mlen
   INTEGER, INTENT(INOUT) :: glen
   INTEGER, INTENT(INOUT) :: topfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  NREC   - number of records to back up
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record
   !  GLEN   - counter to keep track of when to read off WDM file
   !  MLEN   - number of characters retrieved so far (must be <= TLEN)
   !  TOPFG  - indicator flag for beginning of group
   !     0 - not the beginning of the group
   !     1 - beginning of group reached

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(4), SAVE :: ctxt4

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: crec, dind, donfg, inull, itmp
   CHARACTER(1) :: ctmp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ctxt4/"    "/

   !  + + + EXTERNALS + + +
   EXTERNAL wdprps

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   inull = 0
   topfg = 0
   crec = 0
   !  get current data value in CTXT4
   dind = wdrcgo(wdmsfl, drec)
   WRITE(ctxt4, 99001) wibuff(dpos, dind)

   100 donfg = 0
   crec = crec + 1
   loop_1_1: DO
      !     back up until null character
      glen = glen - 1
      IF (glen == 0) THEN
         !        read off WDM file (previous position)
         CALL wdprps(wdmsfl, drec, dpos, dind)
         !        read more text
         WRITE(ctxt4, 99001) wibuff(dpos, dind)
         glen = 4
      END IF
      mlen = mlen - 1
      !           beginning of group
      IF (mlen == 0) topfg = 1
      ctmp = ctxt4(glen:glen)
      itmp = mod(ichar(ctmp), 128)
      !           record terminator
      IF (itmp == inull) donfg = 1
      IF (donfg/=0 .OR. topfg/=0) THEN
         IF (crec >= nrec .OR. topfg/=0) EXIT loop_1_1
         GOTO 100
      END IF
   END DO loop_1_1

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(a4)

END SUBROUTINE wmsbtr


SUBROUTINE wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Starting at the input DREC and DPOS, get and write text to a
   !  sequential file until end of text is reached.  DREC and DPOS
   !  are output as the position at the end of the text.  Usually
   !  used to export text portions of message data-set groups.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(IN) :: tlen
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for output file
   !  TLEN   - total length of text
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cont, glen, i, i256, j, mlen, olen
   CHARACTER(1), DIMENSION(256) :: obuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsgte

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i256 = 256
   glen = 0
   mlen = 0
   loop_1_1: DO

      !     write text lines until cont is 0
      CALL wmsgte(wdmsfl, tlen, i256, drec, dpos, glen, mlen, olen, obuff, cont)
      IF (olen > 0) THEN
         !        output string, then cr/lf
         j = lenstr(olen, obuff)
         WRITE(sucifl, 99001)(obuff(i), i = 1, j)
      ELSE
         !        only write a cr/lf
         WRITE(sucifl, 99001)
      END IF
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(256A1)

END SUBROUTINE wmsgto


SUBROUTINE wmsbcx(wdmsfl, bcwptr, drec, dpos, class, id, order, tlen)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Given pointer to a block control word, return its
   !  record number and position, and the information
   !  stored there (CLASS,ID,ORDER,TLEN).  Usually used
   !  to find start of help information.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: bcwptr
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(OUT) :: class
   INTEGER, INTENT(OUT) :: id
   INTEGER, INTENT(OUT) :: order
   INTEGER, INTENT(OUT) :: tlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  BCWPTR - pointer to block control word
   !  DREC   - record number of data on WDM file
   !  DPOS   - position of data on data record
   !  CLASS  - class of information being added
   !     1 - 1-dimensional parameter
   !     2 - 2-dimensional parameter
   !     3 - text
   !     4 - menu
   !     5 - file
   !  ID     - id for portion of group being added
   !     examples:
   !     CLASS  ID  Description
   !       1     4  default value for parameter field
   !       4     6  help for menu screen
   !       5     3  status of file
   !  ORDER  - order of information
   !  TLEN   - total number of characters in the block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp, wmsbcs

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  split pointer into record/offset
   CALL wdptsp(bcwptr, drec, dpos)
   IF (dpos == 0) THEN
      !     if position was 512, WDPTSP will return as 0, reset to 512
      dpos = 512
      drec = drec - 1
      WRITE(99, *) "In WMSBCX:  Reset DPOS from 0 to 512, DREC-1"
   END IF
   dind = wdrcgo(wdmsfl, drec)
   CALL wmsbcs(wibuff(dpos, dind), class, id, order, tlen)

END SUBROUTINE wmsbcx


SUBROUTINE wmsfbc(wdmsfl, dsn, gnum, drec, dpos, bcword)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get first block control word and its position
   !  for group GNUM in a message data set.
   !  A STOP is encountered when group GNUM does not exist.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(OUT) :: drec
   INTEGER, INTENT(OUT) :: dpos
   INTEGER, INTENT(OUT) :: bcword

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number
   !  GNUM   - group number
   !  DREC   - record number of block control word on WDM file
   !  DPOS   - position of block control word on DREC
   !  BCWORD - block control word

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lind, lpos, lrec, pdat, retcod

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdptsp, wmsqck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  assume group doesnt exist
   bcword = 0

   !  check existence of DSN
   CALL wmsqck(wdmsfl, dsn, gnum, retcod)

   IF (retcod == 1) THEN
      !     all ok, get label index
      CALL wddsck(wdmsfl, dsn, lrec, retcod)
      lind = wdrcgo(wdmsfl, lrec)
      !     get needed pointers
      pdat = wibuff(11, lind)
      lpos = pdat + gnum + 1
      CALL wdptsp(wibuff(lpos, lind), drec, dpos)
      lind = wdrcgo(wdmsfl, drec)
      bcword = wibuff(dpos, lind)
   ELSE
      !     bad group number
      OPEN(UNIT = 88, file="BADWDM.FIL", status="UNKNOWN")
      WRITE(88, *)
      WRITE(88, *) "BAD WDMSFL,DSN,GNUM,RETCOD", wdmsfl, dsn, gnum, retcod
      WRITE(88, *)
      CLOSE(UNIT = 88)
      STOP
   END IF

END SUBROUTINE wmsfbc


SUBROUTINE wmsidp(wdmsfl, dsn, gnum, id, drec, dpos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Return the record number and position on the WDM
   !  file for the given ID.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: id
   INTEGER, INTENT(OUT) :: drec
   INTEGER, INTENT(OUT) :: dpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  GNUM   - group number in data set
   !  ID     - identification of information
   !  DREC   - record number on WDM file (0 returned if no match)
   !  DPOS   - position on record (0 returned if no match)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, class, dind, i, ilen, imatch, lid, order, rdwrfg, tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxdv, wdnxps, wmsbcs, wmsfbc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rdwrfg = 1
   imatch = 0
   !  get first block control word for group
   CALL wmsfbc(wdmsfl, dsn, gnum, drec, dpos, bcword)
   loop_1_1: DO

      !     look through group for matching ids
      IF (bcword == 0) THEN
         !        ids never matched or bad group
         drec = 0
         dpos = 0
         imatch = -1
      ELSE
         !        split block control word
         CALL wmsbcs(bcword, class, lid, order, tlen)
         !        do ids match
         IF (lid == id) THEN
            !           ids match, return record and position
            imatch = 1
         ELSE
            !           ids dont match, skip to next BCWORD
            ilen = tlen / 4
            !             one more value to skip
            IF (mod(tlen, 4)/=0) ilen = ilen + 1
            DO i = 1, ilen
               CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, dind)
            END DO
            !           get the next block control word
            CALL wdnxdv(wdmsfl, drec, dpos, bcword)
         END IF
      END IF
      IF (imatch/=0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE wmsidp


SUBROUTINE wmsskb(wdmsfl, tlen, drec, dpos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Position DREC and DPOS at the end of the current data block.
   !  DREC and DPOS are assumed to be input as the start of the block.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: tlen
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  TLEN   - total number of characters to skip
   !  DREC   - record number on WDM file
   !  DPOS   - position on record DREC

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: hlen, i, lind, rdwrfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxps

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rdwrfg = 1
   hlen = tlen / 4
   IF (mod(tlen, 4) > 0) hlen = hlen + 1
   DO i = 1, hlen
      CALL wdnxps(wdmsfl, rdwrfg, drec, dpos, lind)
   END DO

END SUBROUTINE wmsskb
