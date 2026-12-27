!

SUBROUTINE wadqck(messfl, dsn, atind, atchk)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  given attribute offset for this data set check to see
   !  if the attribute already exists on WDM file, return
   !  0 if not exist, otherwise return absolute index number

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: atind
   INTEGER, INTENT(OUT) :: atchk

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for WDM message file
   !  DSN    - data-set number on WDM file
   !  ATIND  - attribute number being checked
   !  ATCHK  - flag indicating attribute existance,
   !     0 - doesnt exist, 1 - exists, (-) - bad return code value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstyp, idum, itmp, lind, lpos, lrec, mxqnum, pdat, pdatv, retcod

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL watwds, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dstyp = 8
   CALL wdschk(messfl, dsn, dstyp, lrec, idum, retcod)

   !  see if question exists
   lind = wdrcgo(messfl, lrec)
   pdat = wibuff(11, lind)
   pdatv = wibuff(12, lind)
   mxqnum = pdatv - pdat - 2
   IF (atind > 0 .AND. atind <= mxqnum) THEN
      !     reasonable ATIND
      lpos = pdat + 2 + 4 * (atind - 1)
      IF (wibuff(lpos, lind) == 0) THEN
         !        doesnt exist
         atchk = 0
      ELSE
         !        get absolute attribute index
         itmp = wibuff(lpos + 1, lind)
         CALL watwds(itmp, idum, atchk)
      END IF
   ELSE
      !     bad QNUM, doesn't exist
      atchk = 0
   END IF

END SUBROUTINE wadqck


SUBROUTINE wadnsa(messfl, dsinit, saind)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: maxdsn = 10

   !  + + + PURPOSE + + +
   !  given a search attribute index, determine if it exists
   !  on the message file, if not return the next existing
   !  index or value of 0 for no more attributes

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: dsinit
   INTEGER, INTENT(INOUT) :: saind

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  DSINIT - flag indicating if data-set buffer is to be updated
   !  SAIND  - attribute index

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(2, maxdsn), SAVE :: attind
   INTEGER, DIMENSION(maxdsn), SAVE :: dsnbuf
   INTEGER, SAVE :: dsncnt

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: donfg, i, lsaind

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL waddsi, wadqck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  WRITE(*,*) 'wadnsa:',MESSFL,DSINIT,SAIND
   !       update buffers of data-set numbers and start/end attributes
   IF (dsinit == 1) CALL waddsi(messfl, maxdsn, dsncnt, dsnbuf, attind)

   IF (dsncnt > 0) THEN
      !     attribute data sets exist
      donfg = 0
      i = 0
      50 i = i + 1
      IF (saind >= attind(1, i) .AND. saind <= attind(2, i)) THEN
         !        current index would be on this data set
         donfg = 1
         lsaind = saind - attind(1, i)
         loop_1_1: DO
            !           move along data set to find first valid attribute
            !           see if this attribute exists
            lsaind = lsaind + 1
            CALL wadqck(messfl, dsnbuf(i), lsaind, saind)
            IF (saind/=0) EXIT loop_1_1
         END DO loop_1_1
      ELSE IF (saind < attind(1, i)) THEN
         !        some missing, this is the next one
         saind = attind(1, i)
         donfg = 1
      END IF
      IF (i < dsncnt .AND. donfg == 0) GOTO 50

      !         index not out on message file
      IF (donfg == 0) saind = 0
   ELSE
      !     no attributes exist
      saind = 0
   END IF

END SUBROUTINE wadnsa


SUBROUTINE wadadi(messfl, dsn, atind, id, ilen, ibuff, inum, ival)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  put attribute data set information on WDM message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: atind
   INTEGER, INTENT(IN) :: id
   INTEGER, INTENT(IN) :: ilen
   CHARACTER(1), INTENT(IN), DIMENSION(ilen) :: ibuff
   INTEGER, INTENT(IN) :: inum
   INTEGER, INTENT(IN), DIMENSION(inum) :: ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for WDM message file
   !  DSN    - data-set number on WDM file
   !  ATIND  - question number being added
   !  ID     - id for portion of attribute being stored
   !  ILEN   - length of input buffer
   !  IBUFF  - input buffer of character data to store
   !  INUM   - number of integer values to store
   !  IVAL   - input buffer of integer parameters to store

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: batind, brec, grcnt, lid, lrec, pdat, pdatvl, tlen
   INTEGER, SAVE :: bind, bpos, dind, dpos, drec, glen, ldsn

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ctlen, dstyp, i, idum, iflg, lind, lpos, mxngr, newpos, pdatv, qword, rdwrfg, retcod

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, watwdc, wdptcl, wdrcgo, wdrcgx

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA dpos, dind, drec, bind, bpos, glen, ldsn/0, 0, 0, 0, 0, 0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxps, wdptsp, wdrcup, wdschk, wmspte

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rdwrfg = 2
   retcod = 0

   IF (id == 2) THEN
      !     end of group, finish label definition and update pointers
      CALL wdnxps(messfl, rdwrfg, drec, dpos, dind)
      wibuff(dpos, dind) = 0
      CALL wdrcup(messfl, dind)
      !     new free data position
      CALL wdnxps(messfl, rdwrfg, drec, dpos, dind)
      newpos = wdptcl(drec, dpos)
      !     update label pointer to free data position
      lind = wdrcgo(messfl, lrec)
      wibuff(pdat + 1, lind) = newpos
      !     put type, length, data set usage, update flag in 4th label pos
      lpos = pdat + 2 + 4 * (atind - batind)
      wibuff(lpos + 3, lind) = ival(1)
      CALL wdrcup(messfl, lind)
   ELSE IF (id == 1) THEN
      !     new group
      dstyp = 8
      !     check existance of data set
      CALL wdschk(messfl, dsn, dstyp, lrec, grcnt, retcod)

      IF (dsn/=ldsn) THEN
         !        on a new data set, set base attribute index
         ldsn = dsn
         batind = atind
      END IF

      IF (retcod == 0) THEN
         !        space for another attribute?
         lind = wdrcgo(messfl, lrec)
         pdat = wibuff(11, lind)
         pdatv = wibuff(12, lind)
         mxngr = (pdatv - pdat - 1) / 4
         !           no more room for more attributes on this dsn
         IF (atind - batind + 1 > mxngr) retcod = -121
      END IF

      IF (retcod == 0) THEN
         !        ok to add attribute to this data set
         grcnt = grcnt + 1
         wibuff(pdat, lind) = grcnt
         !        get free data pos
         pdatvl = wibuff(pdat + 1, lind)
         CALL wdptsp(pdatvl, drec, dpos)
         dind = wdrcgo(messfl, drec)
         IF (dpos == 0) THEN
            !           start the question on the next record,
            !           first reset record to current value
            idum = 0
            drec = drec - 1
            dind = wdrcgx(messfl, idum, drec)
            drec = recno(dind)
            dpos = 5
            pdatvl = wdptcl(drec, dpos)
         END IF
         !        put name, index, and pointer to details on start of label
         lind = wdrcgo(messfl, lrec)
         lpos = pdat + 2 + 4 * (atind - batind)
         wibuff(lpos, lind) = ival(1)
         wibuff(lpos + 1, lind) = ival(2)
         wibuff(lpos + 2, lind) = pdatvl
         CALL wdrcup(messfl, lind)
      END IF
      lid = 1
   ELSE
      !     store this portion of group block control word
      IF (id == 3 .OR. id == 5) THEN
         !        storing integer parms, length of 4 for each value
         ctlen = (4 * inum) - 1
         iflg = 1
      ELSE
         !        storing character data
         ctlen = lenstr(ilen, ibuff)
         !           blank line, leave blank characters
         IF (ctlen == 0) ctlen = 1
         iflg = 0
      END IF
      IF (lid == id) THEN
         !        continuation of previous information
         tlen = tlen + ctlen + 1
      ELSE
         !        new portion of group, update length and block pos
         glen = 0
         tlen = ctlen + 1
         !           DREC/DPOS at end of last info put, need to update
         IF (lid/=1) CALL wdnxps(messfl, rdwrfg, drec, dpos, dind)
         bpos = dpos
         brec = drec
         lid = id
      END IF
      !     put block control word at start of info
      bind = wdrcgo(messfl, brec)
      qword = watwdc(id, tlen)
      wibuff(bpos, bind) = qword
      CALL wdrcup(messfl, bind)

      IF (iflg == 0) THEN
         !        character buffer to store
         CALL wmspte(messfl, ctlen, ibuff, drec, dpos, glen)

      ELSE
         !        store integer word(s)
         DO i = 1, inum
            CALL wdnxps(messfl, rdwrfg, drec, dpos, dind)
            wibuff(dpos, dind) = ival(i)
         END DO
         CALL wdrcup(messfl, dind)
      END IF
   END IF

END SUBROUTINE wadadi


SUBROUTINE wadgtl(messfl, dsn, atind, atnam, dptr, attyp, atlen, atuswd, atupd)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  given attribute index, get type, length, data set usage,
   !  and update flag as well as starting pos of other data

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: atind
   CHARACTER(1), INTENT(OUT), DIMENSION(6) :: atnam
   INTEGER, INTENT(OUT) :: dptr
   INTEGER, INTENT(OUT) :: attyp
   INTEGER, INTENT(OUT) :: atlen
   INTEGER, INTENT(OUT) :: atuswd
   INTEGER, INTENT(OUT) :: atupd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for WDM message file
   !  DSN    - data-set number on WDM file
   !  ATIND  - attribute index
   !  ATNAM  - attribute name
   !  DPTR   - pointer to start of other attribute data
   !  ATTYP  - attribute typ
   !  ATLEN  - attribute length
   !  ATUSWD - integer word of required and optional data set usage
   !  ATUPD  - attribute update flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: batind, i, itmp, j, lind, lpos, lrec, pdat, retcod
   INTEGER, DIMENSION(2) :: ival

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wattsp, watwds, wddsck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get label index
   CALL wddsck(messfl, dsn, lrec, retcod)
   lind = wdrcgo(messfl, lrec)
   !  get needed pointers
   pdat = wibuff(11, lind)
   !  find base attribute
   lpos = pdat + 3
   itmp = wibuff(lpos, lind)
   CALL watwds(itmp, i, batind)
   !  now find attribute position based on offset of base index
   lpos = pdat + 2 + 4 * (atind - batind)
   !  get first two words to build name
   ival(1) = wibuff(lpos, lind)
   itmp = wibuff(lpos + 1, lind)
   !  split second word into last part of name
   CALL watwds(itmp, ival(2), i)
   !  build name
   itmp = ival(1)
   DO j = 1, 6
      atnam(j) = char(mod(itmp, 256))
      IF (j == 4) THEN
         !        switch to second word
         itmp = ival(2)
      ELSE
         itmp = itmp / 256
      END IF
   END DO
   !  get pointer to start of data
   dptr = wibuff(lpos + 2, lind)
   !  get last word of label containing attribute parms
   ival(1) = wibuff(lpos + 3, lind)
   CALL wattsp(ival(1), attyp, atlen, atuswd, atupd)

END SUBROUTINE wadgtl


SUBROUTINE waddsi(messfl, dsnmax, dsncnt, dsn, attind)
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determine the data-set numbers containing the attribute data sets
   !  and the first and last attributes on each data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: messfl
   INTEGER :: dsnmax
   INTEGER, INTENT(INOUT) :: dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(dsnmax) :: dsn
   INTEGER, INTENT(INOUT), DIMENSION(2, dsnmax) :: attind

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for WDM message file
   !  DSNMAX - maximum number of attribute data sets
   !  DSNCNT - number of data sets containing attributes
   !  DSN    - array of data-set numbers containing attributes
   !  ATTIND - array of first and last attributes on each data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, itmp, ival, j, lind, lpdat, lpos, lrec, pdatv, retcod

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL watwds, wddsck, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  WRITE(*,*) 'waddsi:',MESSFL,DSNMAX
   j = 0
   CALL zipi(dsnmax, j, dsn)
   i = dsnmax * 2
   CALL zipi(i, j, attind)

   dsncnt = 1
   !  try the next data set
   !         need to increment counter
   100 IF (dsn(dsncnt) > 0) dsncnt = dsncnt + 1

   IF (dsncnt == 1) THEN
      !     get first data set from main record label
      lrec = 1
      lind = wdrcgo(messfl, lrec)
      i = ptsnum + 15
      dsn(dsncnt) = wibuff(i, lind)
   ELSE
      !     get next data set from last data-set label
      dsn(dsncnt) = wibuff(2, lind)
   END IF
   !  WRITE(*,*) 'next attr data set:',DSNCNT,DSN(DSNCNT)
   IF (dsn(dsncnt) > 0) THEN
      !     process this data set
      CALL wddsck(messfl, dsn(dsncnt), lrec, retcod)
      lind = wdrcgo(messfl, lrec)
      lpdat = wibuff(11, lind)
      pdatv = wibuff(12, lind)
      lpos = lpdat + 2
      IF (wibuff(lpos, lind) > 0) THEN
         !        get first label index
         ival = wibuff(lpos + 1, lind)
         CALL watwds(ival, i, attind(1, dsncnt))
         !        now find last label
         lpos = pdatv
         loop_1_1: DO
            !           back up to last label and get index
            lpos = lpos - 4
            IF (wibuff(lpos, lind)/=0) THEN
               !              get last label index
               ival = wibuff(lpos + 1, lind)
               CALL watwds(ival, i, attind(2, dsncnt))
               EXIT loop_1_1
            END IF
         END DO loop_1_1
         !        WRITE(*,*) 'found:',DSNCNT,ATTIND(1,DSNCNT),ATTIND(2,DSNCNT)
      ELSE
         !        nothing out on this data set, ignore it
         dsn(dsncnt) = 0
         !        WRITE(*,*) 'nothing in data set'
      END IF
      IF (dsncnt > 1) THEN
         !        sort indices
         i = dsncnt
         loop_1_2: DO
            IF (attind(1, i) < attind(1, i - 1)) THEN
               !              need to switch these indices
               itmp = attind(1, i)
               attind(1, i) = attind(1, i - 1)
               attind(1, i - 1) = itmp
               itmp = attind(2, i)
               attind(2, i) = attind(2, i - 1)
               attind(2, i - 1) = itmp
               itmp = dsn(i)
               dsn(i) = dsn(i - 1)
               dsn(i - 1) = itmp
            END IF
            i = i - 1
            IF (i <= 1) EXIT loop_1_2
         END DO loop_1_2
      END IF
   END IF
   IF (dsn(dsncnt) > 0 .AND. dsncnt < dsnmax) GOTO 100

   !       count is one ahead of actual total
   IF (dsn(dsncnt) == 0) dsncnt = dsncnt - 1

   !  WRITE(*,*) 'WADDSI:',DSNCNT,DSNMAX
   !  IF (DSNCNT.GT.0) THEN
   !  DO 40 I= 1,DSNMAX
   !  WRITE(*,*) I,DSN(I),ATTIND(1,I),ATTIND(2,I)
   !40     CONTINUE
   !  END IF

END SUBROUTINE waddsi


SUBROUTINE wdcrdt(wdmsfl, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set 16-character DSN creation date attribute

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - timeseries data-set number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(4) :: date
   INTEGER :: saind

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdmodt, wdsetd, wdsysd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   saind = 443
   CALL wdsysd(date)
   CALL wdsetd(wdmsfl, dsn, saind, date)
   CALL wdmodt(wdmsfl, dsn)

END SUBROUTINE wdcrdt


SUBROUTINE wdmodt(wdmsfl, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set 16-character DSN modification date attribute

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - timeseries data-set number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(4) :: date
   INTEGER :: saind

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdsetd, wdsysd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   saind = 444
   CALL wdsysd(date)
   CALL wdsetd(wdmsfl, dsn, saind, date)

END SUBROUTINE wdmodt


SUBROUTINE wdsetd(wdmsfl, dsn, saind, date)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set 16-character date attribute

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: saind
   INTEGER, INTENT(IN), DIMENSION(4) :: date

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - timeseries data-set number
   !  SAIND  - search attribute index (443 for DATCRE, 444 for DATMOD)
   !  DATE   - integer array containing character representation of date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, psaval, retcod, rind, salen, satyp, tdsfrc

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdrcup, wdsasp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  determine where data set starts
   CALL wddsck(wdmsfl, dsn, tdsfrc, retcod)
   IF (retcod == 0) THEN
      !     bring label into memory
      rind = wdrcgo(wdmsfl, tdsfrc)
      IF ((rind <= 0) .OR. (rind > 512)) THEN
         !        invalid record
         WRITE(99, *) "BAD RIND:  WDMSFL,DSN,TDSFRC,RIND", wdmsfl, dsn, tdsfrc, rind
      ELSE
         !        look for attribute
         salen = 16
         satyp = 3
         !        where do we put it?
         CALL wdsasp(saind, salen, satyp, wibuff(1, rind), psaval, retcod)
         IF ((retcod == -102) .OR. (retcod == 0)) THEN
            !           attribute already present or successfully added, fill in value
            DO i = 1, 4
               wibuff(psaval + i - 1, rind) = date(i)
            END DO
            CALL wdrcup(wdmsfl, rind)
         END IF
      END IF
   END IF

END SUBROUTINE wdsetd
