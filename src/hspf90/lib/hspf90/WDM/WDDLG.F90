!

SUBROUTINE wdlang(Wdmsfl, Dsn, Grtyp, Att1, Att2, Lrec, Drec, Dpos, Grcnt, Pdat, Pdatvl, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  ** not normally called by application programmer, see WDLPUT **
   !  add new DLG group to WDM file,
   !  check existence of DSN and initialize related parms

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Grtyp
   INTEGER, INTENT(IN) :: Att1
   INTEGER, INTENT(IN) :: Att2
   INTEGER, INTENT(OUT) :: Lrec
   INTEGER, INTENT(INOUT) :: Drec
   INTEGER, INTENT(INOUT) :: Dpos
   INTEGER, INTENT(INOUT) :: Grcnt
   INTEGER, INTENT(INOUT) :: Pdat
   INTEGER, INTENT(INOUT) :: Pdatvl
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  GRTYP  - type of DLG group (1- LINE, 2- AREA, 3- NODE)
   !  ATT1   - user defined major attribute of group being added
   !  ATT2   - user defined minor attribute of group being added
   !  LREC   - record number of label on WDM file
   !  DREC   - record number of new data group on WDM file
   !  DPOS   - position on DREC of start of new data group
   !  GRCNT  - number of groups on data set
   !  PDAT   - pointer to group pointers
   !  PDATVL - pointer to beginning for new data (DREC,DPOS)
   !  RETCOD - return code
   !  0 - DLG group added successfully
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -51 - no space for another DLG on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: blcnt, dind, dlprec, dstyp, grword, i, idum, lind, lpos, mxngr, pdatv, saind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdlicv, wdptcl, wdrcgo, wdrcgx, wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp, wdrcup, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   idum = 0
   Retcod = 0
   !  check existance
   dstyp = 5
   CALL wdschk(Wdmsfl, Dsn, dstyp, Lrec, Grcnt, Retcod)

   IF (Retcod == 0) THEN
      !     space for another DLG?
      lind = wdrcgo(Wdmsfl, Lrec)
      Pdat = WIbuff(11, lind)
      pdatv = WIbuff(12, lind)
      mxngr = (pdatv - Pdat - 1) / 2
      !         no space for another DLG
      IF (Grcnt > mxngr) Retcod = -51
   END IF

   IF (Retcod == 0) THEN
      !     ok to add the group to this data set
      Pdatvl = WIbuff(Pdat + 1, lind)
      !     increment DLG group count
      Grcnt = Grcnt + 1
      !     default pointer new record flag to no
      dlprec = 0
      !     get pointer record flag from label if available
      saind = 31
      i = wdsasv(saind, WIbuff(1, lind))
      !         use pointer record flag from data set label
      IF (i > 0) dlprec = WIbuff(i, lind)
      !     get start of data (record and position)
      CALL wdptsp(Pdatvl, Drec, Dpos)
      dind = wdrcgo(Wdmsfl, Drec)
      IF (dlprec == 1 .OR. Dpos > 512 .OR. Dpos == 0) THEN
         !        start the DLG on the next record
         !           actually on prev record
         IF (Dpos == 0) Drec = Drec - 1
         !        write(*,*) 'add record for new group after:',DREC,DPOS
         dind = wdrcgx(Wdmsfl, idum, Drec)
         Drec = REcno(dind)
         !        write(*,*) '    record added is           :',DREC
         Dpos = 5
         Pdatvl = wdptcl(Drec, Dpos)
      END IF

      !     write(*,*) 'add group at:',DREC,DPOS
      !     calculate general group info word
      blcnt = 1
      grword = wdlicv(Grtyp, Att1, Att2, blcnt)
      lpos = Pdat + 2 + 2 * (Grcnt - 1)
      WIbuff(lpos, lind) = grword
      WIbuff(lpos + 1, lind) = Pdatvl
      CALL wdrcup(Wdmsfl, lind)
   END IF

END SUBROUTINE wdlang


SUBROUTINE wdlput(Wdmsfl, Dsn, Itype, Att1, Att2, Id, Len, Dlgbuf, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  store DLG header or coordinate pairs on WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Itype
   INTEGER, INTENT(IN) :: Att1
   INTEGER, INTENT(IN) :: Att2
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(IN) :: Len
   REAL, INTENT(IN), DIMENSION(Len) :: Dlgbuf
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  ITYPE  - type of DLG info (1- LINE, 2- AREA, 3- NODE)
   !  ATT1   - major attribute value
   !  ATT2   - minor attribute value
   !  ID     - id of information being stored (1-header, 2-data)
   !  LEN    - length of information being stored (4 byte words)
   !  DLGBUF - buffer of information being stored
   !  header: 1- internal id
   !  2- X coordinate of centroid
   !  3- Y coordinate of centroid
   !  4:LEN - text description of group
   !  data    1,3,5,...,LEN-1 - X coordinates of data
   !  2,4,6,...,LEN   - Y coordinates of data
   !  RETCOD - return code
   !  0 - DLG data added successfully
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -51 - no space for another DLG on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: dpos, drec, grcnt, lgrp, lrec, pdat, pdatvl
   INTEGER, SAVE :: i0, latt1, latt2, ldsn, ltype, rdwrfg

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bind, bpos, brec, dind, dstyp, i, lind, lpos, newpos, qword, saind, tind, tpos, &
         & trec, tsprec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdlbcv, wdptcl, wdrcdl, wdrcgo, wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, ltype, latt1, latt2, ldsn, rdwrfg/0, 0, 0, 0, 0, 2/

   !  + + + EXTERNALS + + +
   EXTERNAL wdlang, wdllck, wdmodt, wdnxps, wdptsp, wdrcup, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0

   IF (ltype/=Itype .OR. latt1/=Att1 .OR. latt2/=Att2 .OR. ldsn/=Dsn) THEN
      !     different data than last time, see if group exists for this type
      CALL wdllck(Wdmsfl, Dsn, Itype, Att1, Att2, lgrp)
      IF (lgrp == 0) THEN
         !        group does not exist, add it
         !        set up and get parms for new group
         CALL wdlang(Wdmsfl, Dsn, Itype, Att1, Att2, lrec, drec, dpos, grcnt, pdat, pdatvl, &
               & Retcod)
         !        save space for pointer to free position within group
         CALL wdnxps(Wdmsfl, rdwrfg, drec, dpos, dind)
         lgrp = grcnt
      ELSE
         !        group exists, determine label record and group count
         dstyp = 5
         CALL wdschk(Wdmsfl, Dsn, dstyp, lrec, grcnt, Retcod)
         lind = wdrcgo(Wdmsfl, lrec)
         lpos = pdat + 2 * (lgrp - 1) + 3
         !        is pointer new record on? (default no)
         tsprec = 0
         saind = 31
         i = wdsasv(saind, WIbuff(1, lind))
         !           use pointer record flag from data set label
         IF (i > 0) tsprec = WIbuff(i, lind)
         IF (tsprec == 1 .OR. lgrp == grcnt) THEN
            !           new record for each group or on last group, ok to add data
            !           determine start of data for this group
            pdatvl = WIbuff(lpos, lind)
            CALL wdptsp(pdatvl, brec, bpos)
            !           determine next free position from first data value
            bind = wdrcgo(Wdmsfl, brec)
            CALL wdptsp(WIbuff(bpos, bind), drec, dpos)
            !           write(*,*) 'add to group brec,bpos:',brec,bpos
            !           write(*,*) '             drec,dpos:',drec,dpos
         END IF
      END IF
      !     update current dsn, type, and attributes
      ldsn = Dsn
      ltype = Itype
      latt1 = Att1
      latt2 = Att2
   ELSE IF (dpos == 512) THEN
      !     need to delete empty next record
      dind = wdrcgo(Wdmsfl, drec)
      trec = WIbuff(4, dind)
      !         its there to delete
      IF (trec > 0) i = wdrcdl(Wdmsfl, trec)
   END IF

   !  write(*,*) 'adding type:',ID,' at:',DREC,DPOS
   IF (Retcod == 0) THEN
      !     store this portion of group block control word
      dind = wdrcgo(Wdmsfl, drec)
      IF (Id == 1) THEN
         !        header-store id, type, and length
         qword = wdlbcv(Id, Itype, i0, Len)
         WIbuff(dpos, dind) = qword
      ELSE IF (Id == 2) THEN
         !        data-store id and length
         qword = wdlbcv(Id, i0, i0, Len)
         WIbuff(dpos, dind) = qword
      END IF
      !     store data or header values
      DO i = 1, Len
         CALL wdnxps(Wdmsfl, rdwrfg, drec, dpos, dind)
         !        if (dpos.eq.5) then
         !        write(*,*) 'new record:',DREC
         !        end if
         WRbuff(dpos, dind) = Dlgbuf(i)
      END DO
      !     new free data position
      CALL wdnxps(Wdmsfl, rdwrfg, drec, dpos, dind)
      WIbuff(dpos, dind) = 0
      newpos = wdptcl(drec, dpos)
      CALL wdptsp(pdatvl, brec, bpos)
      !         different records
      IF (brec/=drec) CALL wdrcup(Wdmsfl, dind)
      bind = wdrcgo(Wdmsfl, brec)
      WIbuff(bpos, bind) = newpos
      CALL wdrcup(Wdmsfl, bind)
      IF (lgrp == grcnt) THEN
         !        free data pos for data set has changed, store new label info
         !        next free pos (for a group) is one position further
         trec = drec
         tpos = dpos
         CALL wdnxps(Wdmsfl, rdwrfg, trec, tpos, tind)
         !        write (*,*) 'end of add:',DREC,DPOS,TREC,TPOS
         newpos = wdptcl(trec, tpos)
         lind = wdrcgo(Wdmsfl, lrec)
         WIbuff(pdat, lind) = grcnt
         WIbuff(pdat + 1, lind) = newpos
         CALL wdrcup(Wdmsfl, lind)
      END IF
      !     set dataset modification date attribute
      CALL wdmodt(Wdmsfl, Dsn)
   END IF

END SUBROUTINE wdlput


SUBROUTINE wdlget(Wdmsfl, Dsn, Itype, Att1, Att2, Len, Id, Olen, Dlgbuf, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  retrieve DLG header or coordinate pairs from WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Itype
   INTEGER, INTENT(IN) :: Att1
   INTEGER, INTENT(IN) :: Att2
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(INOUT) :: Id
   INTEGER, INTENT(INOUT) :: Olen
   REAL, INTENT(OUT), DIMENSION(Len) :: Dlgbuf
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  ITYPE  - type of DLG info (1- LINE, 2- AREA, 3- NODE)
   !  ATT1   - major attribute value
   !  ATT2   - minor attribute value
   !  LEN    - maximum length of information being retrieved (4 byte words)
   !  ID     - id of information being retrieved (0-either,1-header, 2-data)
   !  OLEN   - actual length of output buffer
   !  DLGBUF - buffer of information being retrieved
   !  RETCOD - return code
   !  2 - no more data in this group
   !  1 - more of current id remaining
   !  0 - DLG data retrieved successfully
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -50 - major and minor attributes not found on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: dpos, drec, lgrp, lrec
   INTEGER, SAVE :: irem, latt1, latt2, ldsn, ltype, rdwrfg

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dind, donfg, dstyp, grcnt, i, idum, ilen, ival, lid, lind, lpos, pdat, qword

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ldsn, irem, ltype, latt1, latt2, rdwrfg/0, 0, 0, 0, 0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL wdlbsp, wdllck, wdnxps, wdptsp, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   Olen = 0

   IF (ltype/=Itype .OR. latt1/=Att1 .OR. latt2/=Att2 .OR. ldsn/=Dsn) THEN
      !     looking to retrieve different info, search for new group
      CALL wdllck(Wdmsfl, Dsn, Itype, Att1, Att2, lgrp)
      IF (lgrp > 0) THEN
         !        new group found, get label record
         dstyp = 5
         CALL wdschk(Wdmsfl, Dsn, dstyp, lrec, grcnt, Retcod)
         !        pointer to start of data
         lind = wdrcgo(Wdmsfl, lrec)
         pdat = WIbuff(11, lind)
         lpos = pdat + 2 * (lgrp - 1) + 3
         !        determine start of data for this group
         CALL wdptsp(WIbuff(lpos, lind), drec, dpos)
         !        reset remaining data to zero for new info
         irem = 0
         !        update current dsn, data type, and attributes
         ltype = Itype
         latt1 = Att1
         latt2 = Att2
         ldsn = Dsn
      ELSE
         !        major and minor attributes not found on this data set
         Retcod = -50
      END IF
   END IF

   IF (Retcod == 0 .AND. lgrp > 0) THEN
      !     all ok, retrieve requested data
      IF (irem == 0) THEN
         Loop_1_1: DO
            !           no data waiting to be retrieved, read next word
            CALL wdnxps(Wdmsfl, rdwrfg, drec, dpos, dind)
            qword = WIbuff(dpos, dind)
            IF (qword > 0) THEN
               !              have a value to split
               CALL wdlbsp(qword, lid, idum, ival, ilen)
               IF (lid == Id .OR. Id == 0) THEN
                  !                 looking for this ID
                  donfg = 1
                  !                 set ID so calling routine knows type of info returned
                  Id = lid
                  !                 set length of info to retrieve
                  irem = ilen
               ELSE
                  !                 not this ID, check next one
                  donfg = 0
                  IF (ilen > 0) THEN
                     !                    skip to end of this data
                     DO i = 1, ilen
                        CALL wdnxps(Wdmsfl, rdwrfg, drec, dpos, dind)
                     END DO
                  END IF
               END IF
            ELSE
               !              no value, end of this group
               Retcod = 2
               donfg = 1
               !              reset current values
               ltype = 0
               latt1 = 0
               latt2 = 0
               ldsn = 0
            END IF
            IF (donfg/=0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF

      IF (irem > 0) THEN
         !        retrieve up to LEN values of IREM
         IF (irem > Len) THEN
            !           more values to retrieve than we can handle in buffer
            Olen = Len
            irem = irem - Len
            Retcod = 1
         ELSE
            !           just retrieve IREM values
            Olen = irem
            irem = 0
         END IF
         IF (Olen > 0) THEN
            !           retrieve OLEN values
            DO i = 1, Olen
               !              get the data
               CALL wdnxps(Wdmsfl, rdwrfg, drec, dpos, dind)
               Dlgbuf(i) = WRbuff(dpos, dind)
            END DO
         END IF
      END IF
   END IF

END SUBROUTINE wdlget


SUBROUTINE wdllck(Wdmsfl, Dsn, Type, Att1, Att2, Lgrp)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  ** not normally called by application programmer, see WDLPUT/GET **
   !  search for group with desired data type and attributes

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Type
   INTEGER, INTENT(IN) :: Att1
   INTEGER, INTENT(IN) :: Att2
   INTEGER, INTENT(INOUT) :: Lgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data set on WDM file
   !  TYPE   - type of DLG information (1- line,2- area,3- node)
   !  ATT1   - major attribute
   !  ATT2   - minor attribute
   !  LGRP   - group number of the desired type and attributes,
   !  returns 0 if no group found

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstyp, grcnt, idum, latt1, latt2, lchk, lind, lpos, lrec, ltype, pdat, qword, retcod

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdlisp, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lchk = 0
   !  check data set existance, get label record and group count
   dstyp = 5
   CALL wdschk(Wdmsfl, Dsn, dstyp, lrec, grcnt, retcod)

   IF (retcod == 0) THEN
      !     dsn ok
      lind = wdrcgo(Wdmsfl, lrec)
      pdat = WIbuff(11, lind)
      Lgrp = 0
      Loop_1_1: DO
         !        search groups till match found or out of groups
         Lgrp = Lgrp + 1
         lpos = pdat + 2 + 2 * (Lgrp - 1)
         qword = WIbuff(lpos, lind)
         !        split label info word to check for type and attribute match
         CALL wdlisp(qword, ltype, latt1, latt2, idum)
         !        WRITE(99,*) 'lt:',LTYPE,LATT1,LATT2,IDUM,TYPE,ATT1,ATT2,LGRP
         !           type and attributes match
         IF (ltype == Type .AND. latt1 == Att1 .AND. latt2 == Att2) lchk = 1
         IF (lchk/=0 .OR. Lgrp >= grcnt) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   !       we didn't find a match
   IF (lchk == 0) Lgrp = 0

END SUBROUTINE wdllck


SUBROUTINE wdllsu(Wdmsfl, Dsn, Ilen, Olen, Type, Att1, Att2, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  summarize label information for DLG data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Ilen
   INTEGER, INTENT(INOUT) :: Olen
   INTEGER, DIMENSION(Ilen), INTENT(IN) :: Type
   INTEGER, DIMENSION(Ilen), INTENT(IN) :: Att1
   INTEGER, DIMENSION(Ilen), INTENT(IN) :: Att2
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file
   !  ILEN   - maximum size of information buffers
   !  OLEN   - actual amount of information returned (<= ILEN)
   !  TYPE   - buffer of information types on DSN
   !  ATT1   - buffer of major attributes on DSN
   !  ATT2   - buffer of minor attributes on DSN
   !  RETCOD - return code
   !  1 - more groups on DSN
   !  0 - label summary returned successfully
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: grcnt, irem, lrec
   INTEGER, SAVE :: ldsn

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dlword, dstyp, i, idum, ipos, lind, lpos, pdat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ldsn/0/

   !  + + + EXTERNALS + + +
   EXTERNAL wdlisp, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0

   IF (irem == 0 .OR. Dsn/=ldsn) THEN
      !     new data set, check it
      dstyp = 5
      CALL wdschk(Wdmsfl, Dsn, dstyp, lrec, grcnt, Retcod)

      IF (Retcod == 0) THEN
         !        data set all right, continue with summary
         IF (grcnt > Ilen) THEN
            !           more than we can summarize right now
            Retcod = 1
            Olen = Ilen
            irem = grcnt - Ilen
         ELSE
            !           get GRCNT groups
            Olen = grcnt
         END IF
         !        start at first group on label
         ipos = 0
      END IF
      !     reset latest data-set number
      ldsn = Dsn
   ELSE
      !     groups remaining to summarize, continue from last time
      !     adjust starting position on label for this buffer
      ipos = grcnt - irem
      IF (irem > Ilen) THEN
         !        more than we can summarize right now
         Retcod = 1
         Olen = Ilen
         irem = irem - Ilen
      ELSE
         !        summarize IREM groups
         Olen = irem
         irem = 0
      END IF
   END IF

   IF (Retcod >= 0) THEN
      !     now get summary info off label
      lind = wdrcgo(Wdmsfl, lrec)
      pdat = WIbuff(11, lind)
      DO i = 1, Olen
         !        get OLEN groups of information
         lpos = pdat + 2 * (ipos + i - 1) + 2
         dlword = WIbuff(lpos, lind)
         !        split block control word into type and attributes
         CALL wdlisp(dlword, Type(i), Att1(i), Att2(i), idum)
      END DO
   END IF

END SUBROUTINE wdllsu
