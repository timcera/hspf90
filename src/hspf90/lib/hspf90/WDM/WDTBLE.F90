!

SUBROUTINE wdtbtm(Messfl, Mfid, Tclu, Tgrp, Wdmsfl, Dsn, Tabind, Nrow, Tflds, Tnum, Ttyp, Tlen, &
      & Tcol, Tspa, Mtbnam, Tgrppt, Aflds, Anum, Atyp, Alen, Acol, Aspa, Aclu, Agrp, &
      & Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  put WDM table template on WDM file, return parameters about table

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(1), DIMENSION(2), INTENT(IN) :: Mfid
   INTEGER, INTENT(IN) :: Tclu
   INTEGER, INTENT(IN) :: Tgrp
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Tabind
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(OUT) :: Tflds
   INTEGER, DIMENSION(4), INTENT(OUT) :: Tnum
   CHARACTER(1), DIMENSION(30), INTENT(OUT) :: Ttyp
   INTEGER, DIMENSION(30), INTENT(OUT) :: Tlen
   INTEGER, DIMENSION(30), INTENT(OUT) :: Tcol
   INTEGER, INTENT(OUT) :: Tspa
   CHARACTER(16), INTENT(OUT) :: Mtbnam
   INTEGER, INTENT(INOUT) :: Tgrppt
   INTEGER, INTENT(OUT) :: Aflds
   INTEGER, DIMENSION(4), INTENT(OUT) :: Anum
   CHARACTER(1), DIMENSION(30), INTENT(OUT) :: Atyp
   INTEGER, DIMENSION(30), INTENT(OUT) :: Alen
   INTEGER, DIMENSION(30), INTENT(OUT) :: Acol
   INTEGER, INTENT(OUT) :: Aspa
   INTEGER, INTENT(OUT) :: Aclu
   INTEGER, INTENT(OUT) :: Agrp
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of WDM file containing table definition
   !  MFID   - Message file name id of MESSFL
   !  TCLU   - Message file cluster containing table template
   !  TGRP   - Group number containing table template
   !  WDMSFL - Fortran unit number of WDM file to put table template in
   !  DSN    - Data-set number to put table template in
   !  TABIND - Table identifier number of new table
   !  NROW   - Number of rows in new table
   !  TFLDS  - Number of fields in table
   !  TNUM   - Number of each variable type in table(I-1,R-2,C-3,D-4)
   !  TTYP   - Type of each field in table(I,R,C,D)
   !  TLEN   - Length of each field in table(characters)
   !  TCOL   - Starting column for each field
   !  TSPA   - Space required for each table row(words)
   !  MTBNAM - Name of table from message file
   !  TGRPPT - Pointer to group within DSN
   !  AFLDS  - Number of fields in table extension
   !  ANUM   - Number of each variable type in table extension(I-1,R-2,C-3,D-4)
   !  ATYP   - Type of each field in table extension
   !  ALEN   - Length of each field in table extension
   !  ACOL   - Starting column for each associated field
   !  ASPA   - Space required for table extension
   !  ACLU   - Associated table cluster number
   !  AGRP   - Associated table group number
   !  RETCOD - Return code
   !  -22 - template does not exist
   !  -25 - template already exists
   !  -26 - can't add another table

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dpos, drec, epos, erec, i, lclu, lgrp, lmesfl, lpos, lrec, mxtab, newpos, pdat, &
         & pdatv, pdatvl, rind, tabdim, tabid, tbcnt, totspa

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl, wdrcgo, wdrcgx, wtbdcl, wtbicl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdmodt, wdptsp, wdrcup, wdtbcg, wdtbfn, wdtbsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get actual location of table data set template
   CALL wdtbcg(Messfl, Wdmsfl, Tclu, Tgrp, lmesfl, lclu, lgrp, Retcod)
   !       get table information from message file
   IF (Retcod == 0) CALL wdtbsp(lmesfl, lclu, lgrp, Mtbnam, Tflds, Ttyp, Tlen, Tcol, Tspa, Tnum, &
         & Aclu, Agrp, Aflds, Atyp, Alen, Acol, Aspa, Anum, Retcod)

   IF (Retcod == 0) THEN
      !     does template already exist?
      CALL wdtbfn(Wdmsfl, Dsn, Tabind, Mtbnam, tbcnt, lrec, Tgrppt, i, Retcod)
      IF (Retcod/=1) THEN
         !        template already exists
         Retcod = -25
      ELSE
         Retcod = 0
         !        space for another table?
         rind = wdrcgo(Wdmsfl, lrec)
         pdat = WIbuff(11, rind)
         pdatv = WIbuff(12, rind)
         mxtab = (pdatv - pdat - 1) / 7
         !           can't add another table
         IF (tbcnt + 1 > mxtab) Retcod = -26
      END IF
   END IF

   IF (Retcod == 0) THEN
      !     ok to add new template
      !     calculate total space needed for table
      totspa = Aspa + Tspa * Nrow + 2
      !     calc label info, pointer to table
      pdatvl = WIbuff(pdat + 1, rind)
      !     table dimensions
      tabdim = wtbdcl(Tabind, Nrow, Tspa, Aspa)
      !     table identifier
      tabid = wtbicl(Mfid, Tclu, Tgrp)
      !     table count
      tbcnt = tbcnt + 1

      !     get space for table
      CALL wdptsp(pdatvl, drec, dpos)
      rind = wdrcgo(Wdmsfl, drec)
      IF (dpos > 511 .OR. dpos == 0) THEN
         !        start the table on the next record
         rind = wdrcgx(Wdmsfl, i, drec)
         drec = REcno(rind)
         dpos = 5
         pdatvl = wdptcl(drec, dpos)
      END IF
      !     put header check info at beginning of table
      WIbuff(dpos, rind) = tabid
      WIbuff(dpos + 1, rind) = tabdim
      CALL wdrcup(Wdmsfl, rind)
      !     end of table location
      epos = dpos + totspa
      erec = drec
      IF (epos > 512) THEN
         Loop_1_1: DO
            !           need additional records for this table
            i = 0
            rind = wdrcgx(Wdmsfl, i, erec)
            erec = REcno(rind)
            epos = epos - 508
            IF (epos <= 512) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      !     calc new free space for next table
      newpos = wdptcl(erec, epos)

      !     store label information
      rind = wdrcgo(Wdmsfl, lrec)
      WIbuff(pdat, rind) = tbcnt
      WIbuff(pdat + 1, rind) = newpos
      lpos = pdat + 2 + (Tgrppt - 1) * 7

      READ(Mtbnam, 99001) WIbuff(lpos, rind), WIbuff(lpos + 1, rind), WIbuff(lpos + 2, rind), &
            & WIbuff(lpos + 3, rind)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(4A4)
      WIbuff(lpos + 4, rind) = tabid
      WIbuff(lpos + 5, rind) = tabdim
      WIbuff(lpos + 6, rind) = pdatvl
      !     save revised label
      CALL wdrcup(Wdmsfl, rind)
      !     calc which group the new template points to
      Tgrppt = 1 + (lpos - pdat + 2) / 7
      !     set dataset modification date attribute
      CALL wdmodt(Wdmsfl, Dsn)
   END IF

END SUBROUTINE wdtbtm


SUBROUTINE wdtbfx(Wdmsfl, Dsn, Tabind, Tabnam, Tbcnt, Lrec, Tgrppt, Mfid, Tclu, Tgrp, Nrow, &
      & Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines pointer to the specified table,
   !  also returns its message file cluster and group number

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Tabind
   CHARACTER(16), INTENT(IN) :: Tabnam
   INTEGER, INTENT(OUT) :: Tbcnt
   INTEGER, INTENT(OUT) :: Lrec
   INTEGER, INTENT(OUT) :: Tgrppt
   CHARACTER(1), DIMENSION(2), INTENT(OUT) :: Mfid
   INTEGER, INTENT(OUT) :: Tclu
   INTEGER, INTENT(OUT) :: Tgrp
   INTEGER, INTENT(OUT) :: Nrow
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - table data-set number
   !  TABIND - table identifier number
   !  TABNAM - name of table
   !  TBCNT  - total number of tables in data set
   !  LREC   - label record number
   !  TGRPPT - table group pointer
   !  MFID   - message file name id
   !  TCLU   - table message file cluster number
   !  TGRP   - table message file group number
   !  NROW   - number of rows in table
   !  RETCOD - return code
   !  0 - table found, pointer and other information returned

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lind, lpos, pdat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdtbfn, wtbisp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get specs about table
   CALL wdtbfn(Wdmsfl, Dsn, Tabind, Tabnam, Tbcnt, Lrec, Tgrppt, Nrow, Retcod)

   IF (Retcod == 1) THEN
      !     it doesnt exist yet
      Retcod = -28
      Tclu = 0
      Tgrp = 0
   ELSE IF (Retcod == 0) THEN
      !     get message file info
      lind = wdrcgo(Wdmsfl, Lrec)
      !     point to group pointers
      pdat = WIbuff(11, lind)
      !     point to our group
      lpos = pdat + 2 + (Tgrppt - 1) * 7
      !     get the message file group and offset
      CALL wtbisp(WIbuff(lpos + 4, lind), Mfid, Tclu, Tgrp)
   END IF

END SUBROUTINE wdtbfx


SUBROUTINE wdtbfn(Wdmsfl, Dsn, Tabind, Mtbnam, Tbcnt, Lrec, Tgrppt, Nrow, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines pointer to the specified table,
   !  returns group number of next free space and RETCOD of 1
   !  if not found in a valid table data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Tabind
   CHARACTER(16), INTENT(IN) :: Mtbnam
   INTEGER, INTENT(OUT) :: Tbcnt
   INTEGER, INTENT(OUT) :: Lrec
   INTEGER, INTENT(INOUT) :: Tgrppt
   INTEGER, INTENT(OUT) :: Nrow
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Watershed data management file unit number
   !  DSN    - table data-set number
   !  TABIND - table identifier number
   !  MTBNAM - name of table
   !  TBCNT  - total number of tables in data set
   !  LREC   - label record number
   !  TGRPPT - table group pointer
   !  NROW   - number of rows in table
   !  RETCOD - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, lpos, pdat, rind, wncol, wnext, wtbind
   CHARACTER(16) :: wtbnam

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdschk, wtbdsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Nrow = 0
   Tgrppt = 0
   !  check table data set
   i = 2
   CALL wdschk(Wdmsfl, Dsn, i, Lrec, Tbcnt, Retcod)

   IF (Retcod == 0) THEN
      !     get info about this dsn
      rind = wdrcgo(Wdmsfl, Lrec)
      pdat = WIbuff(11, rind)
      !     pointer to table names
      lpos = pdat - 5
      IF (Tbcnt > 0) THEN
         !        check existing tables
         i = 0
         Loop_1_1: DO
            i = i + 1
            lpos = lpos + 7
            WRITE(wtbnam, 99001) WIbuff(lpos, rind), WIbuff(lpos + 1, rind), WIbuff(lpos + 2, rind)&
                  , &
                  & WIbuff(lpos + 3, rind)

            !           + + + OUTPUT FORMATS + + +
            99001 FORMAT(4A4)
            IF (wtbnam == Mtbnam) THEN
               !              may be a duplicate table name, check index
               CALL wtbdsp(WIbuff(lpos + 5, rind), wtbind, Nrow, wncol, wnext)
               !               already have a template for this table
               IF (wtbind == Tabind) Tgrppt = i
            END IF
            IF (Tgrppt/=0 .OR. i >= Tbcnt) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      IF (Tgrppt == 0) THEN
         !        table template not found
         Retcod = 1
         Nrow = 0
         Tgrppt = Tbcnt + 1
      END IF
   END IF

END SUBROUTINE wdtbfn


SUBROUTINE wdtbsp(Messfl, Tclu, Tgrp, Mtbnam, Tflds, Ttyp, Tlen, Tcol, Tspa, Tnum, Aclu, Agrp, &
      & Aflds, Atyp, Alen, Acol, Aspa, Anum, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get WDM table specifications from message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Tclu
   INTEGER, INTENT(IN) :: Tgrp
   CHARACTER(16), INTENT(OUT) :: Mtbnam
   INTEGER, INTENT(OUT) :: Tflds
   CHARACTER(1), DIMENSION(30), INTENT(OUT) :: Ttyp
   INTEGER, DIMENSION(30), INTENT(OUT) :: Tlen
   INTEGER, DIMENSION(30), INTENT(OUT) :: Tcol
   INTEGER, INTENT(OUT) :: Tspa
   INTEGER, DIMENSION(4), INTENT(OUT) :: Tnum
   INTEGER, INTENT(OUT) :: Aclu
   INTEGER, INTENT(OUT) :: Agrp
   INTEGER, INTENT(OUT) :: Aflds
   CHARACTER(1), DIMENSION(30), INTENT(OUT) :: Atyp
   INTEGER, DIMENSION(30), INTENT(OUT) :: Alen
   INTEGER, DIMENSION(30), INTENT(OUT) :: Acol
   INTEGER, INTENT(OUT) :: Aspa
   INTEGER, DIMENSION(4), INTENT(OUT) :: Anum
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  TCLU   - Message file cluster containing table template
   !  TGRP   - Group number containing table template
   !  MTBNAM - Table name
   !  TFLDS  - Number of fields in table
   !  TTYP   - Type(I,R,C,D,A) of each field
   !  TLEN   - Length of each field
   !  TCOL   - Starting column for each field
   !  TSPA   - Number of columns of table data(fields adjusted for size)
   !  TNUM   - Number of each variable type in table
   !  ACLU   - Associated table cluster
   !  AGRP   - Associated group number
   !  AFLDS  - Number of associated table fields
   !  ATYP   - Type(I,R,C,D,A) of each associated field
   !  ALEN   - Length of each associated field
   !  ACOL   - Starting column for each associated field
   !  ASPA   - Space for table extension
   !  ANUM   - Number of each variable type in table extension
   !  RETCOD - Return code
   !  0 - information successfully obtained

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: agrflg, class, dind, donfg, dpos, drec, glen, i, i16, id, ityp, ival, lclu, lgrp, &
         & mlen, newpos, olen, order, qword, rdwrfg, txtlen
   CHARACTER(1), DIMENSION(16) :: ltbnam

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdnxdv, wdnxps, wmsbcs, wmsfbc, wmsgte, wmsp2s, wmspis, wmsskb, wtbspa

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i16 = 16
   rdwrfg = 1
   donfg = 0
   agrflg = 0
   Retcod = 0
   newpos = 1
   lclu = Tclu
   lgrp = Tgrp
   Loop_1_1: DO

      !     loop until all info for tables retrieved
      IF (newpos == 1) THEN
         !        determine start of data for table
         CALL wmsfbc(Messfl, lclu, lgrp, drec, dpos, qword)
         IF (qword <= 0) THEN
            IF (agrflg == 0) THEN
               !              not a valid table
               Retcod = -23
            ELSE
               !              not a valid associated table
               Retcod = -24
            END IF
         END IF
         newpos = 0
      END IF
      !     get block control word
      dind = wdrcgo(Messfl, drec)
      qword = WIbuff(dpos, dind)
      IF (qword > 0) THEN
         !        get table parameters
         CALL wmsbcs(qword, class, id, order, txtlen)
         IF (id > 0) THEN
            !           get next bit of info
            IF (id == 17) THEN
               !              table name
               glen = 0
               mlen = 0
               CALL wmsgte(Messfl, txtlen, i16, drec, dpos, glen, mlen, olen, ltbnam, i)
               WRITE(Mtbnam, 99001) ltbnam

               !              + + + INPUT FORMATS + + +
               99001 FORMAT(16A1)
            ELSE IF (id == 3 .OR. id == 18) THEN
               !              get the integer value from the WDM file
               CALL wdnxdv(Messfl, drec, dpos, ival)
               IF (id == 3) THEN
                  !                 integer parameters - type, width, and start column
                  IF (agrflg == 1) THEN
                     !                    filling in associated table
                     CALL wmsp2s(ival, ityp, Alen(order), i, i, Acol(order))
                     IF (ityp == 1) THEN
                        Atyp(order) = "I"
                     ELSE IF (ityp == 2) THEN
                        Atyp(order) = "R"
                     ELSE IF (ityp == 3) THEN
                        Atyp(order) = "D"
                     ELSE IF (ityp == 4) THEN
                        Atyp(order) = "C"
                     END IF
                     Aflds = order
                  ELSE
                     !                    fill in main table
                     CALL wmsp2s(ival, ityp, Tlen(order), i, i, Tcol(order))
                     IF (ityp == 1) THEN
                        Ttyp(order) = "I"
                     ELSE IF (ityp == 2) THEN
                        Ttyp(order) = "R"
                     ELSE IF (ityp == 3) THEN
                        Ttyp(order) = "D"
                     ELSE IF (ityp == 4) THEN
                        Ttyp(order) = "C"
                     END IF
                     Tflds = order
                  END IF
               ELSE IF (id == 18) THEN
                  !                 associated table cluster and group
                  CALL wmspis(ival, Aclu, Agrp)
               END IF
            ELSE
               !              skip to next block control word
               CALL wmsskb(Messfl, txtlen, drec, dpos)
            END IF
            !           move to next data position
            CALL wdnxps(Messfl, rdwrfg, drec, dpos, i)
         END IF
         !        done with this tables info
      ELSE IF (agrflg == 0 .AND. Aclu > 0 .AND. Agrp > 0) THEN
         !        still need to get associated table info
         agrflg = 1
         newpos = 1
         lclu = Aclu
         lgrp = Agrp
      ELSE
         !        done with both tables or no associated table to get
         donfg = 1
      END IF
      IF (donfg/=0) THEN

         IF (Retcod == 0) THEN
            !           calc space for each row
            CALL wtbspa(Tflds, Ttyp, Tlen, Tspa, Tnum)
            IF (Aclu > 0) THEN
               !              need space for associated table
               CALL wtbspa(Aflds, Atyp, Alen, Aspa, Anum)
            ELSE
               !              no space needed for associated table
               Aflds = 0
               Aspa = 0
            END IF
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wdtbsp


SUBROUTINE wtbspa(Nflds, Ftyp, Flen, Rwspa, Xnum)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  calculates space required for a row in a table data set and
   !  count types of data

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nflds
   CHARACTER(1), INTENT(IN), DIMENSION(Nflds) :: Ftyp
   INTEGER, INTENT(IN), DIMENSION(Nflds) :: Flen
   INTEGER, INTENT(INOUT) :: Rwspa
   INTEGER, INTENT(INOUT), DIMENSION(4) :: Xnum

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NFLDS  - number of fields in table
   !  FTYP   - type of each field(I,R,D,A,C)
   !  FLEN   - length of each field
   !  RWSPA  - space required for row (4 byte words)
   !  XNUM   - count of each data type in table

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Rwspa = 0
   i = 4
   CALL zipi(i, Rwspa, Xnum)

   DO i = 1, Nflds
      IF (Ftyp(i) == "D") THEN
         !        double prec
         Rwspa = Rwspa + 2
         Xnum(3) = Xnum(3) + 1
      ELSE IF (Ftyp(i) == "I") THEN
         !        integer
         Rwspa = Rwspa + 1
         Xnum(1) = Xnum(1) + 1
      ELSE IF (Ftyp(i) == "R") THEN
         !        decimal
         Rwspa = Rwspa + 1
         Xnum(2) = Xnum(2) + 1
      ELSE
         !        characters, need to know space
         j = (Flen(i) / 4) + 1
         IF (mod(Flen(i), 4) == 0) j = j - 1
         Rwspa = Rwspa + j
         Xnum(4) = Xnum(4) + 1
      END IF
   END DO

   DO i = 1, 4
      IF (Xnum(i) == 0) Xnum(i) = 1
   END DO

END SUBROUTINE wtbspa


SUBROUTINE wdtbsu(Wdmsfl, Dsn, Tabmax, Tabbas, Tabcnt, Tabnam, Tabid, Tabdim, Pdatvl, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get WDM table label info from WDM file table data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Tabmax
   INTEGER, INTENT(IN) :: Tabbas
   INTEGER, INTENT(INOUT) :: Tabcnt
   CHARACTER(1), DIMENSION(16, Tabmax), INTENT(OUT) :: Tabnam
   INTEGER, INTENT(OUT), DIMENSION(Tabmax) :: Tabid
   INTEGER, INTENT(OUT), DIMENSION(Tabmax) :: Tabdim
   INTEGER, INTENT(OUT), DIMENSION(Tabmax) :: Pdatvl
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - WDM table data-set number
   !  TABMAX - Maximum number of tables to get info about
   !  TABBAS - Table base pointer, first group to get info about
   !  TABCNT - Total number of tables found
   !  TABNAM - Name of table
   !  TABID  - Id of table
   !  TABDIM - Dimensions of table
   !  PDATVL - Pointer to table data values
   !  RETCOD - Return code, (+) if more tables than TABMAX

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(16) :: cbuf1
   CHARACTER(16) :: cbuf16
   INTEGER :: i, i16, lind, lpos, lrec, pdat

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(cbuf16, cbuf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, wdschk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i16 = 16

   !  check table data set
   i = 2
   CALL wdschk(Wdmsfl, Dsn, i, lrec, Tabcnt, Retcod)

   Tabcnt = Tabcnt - Tabbas + 1
   IF (Tabcnt <= 0) THEN
      !     no tables to return info about
      Retcod = -27
   ELSE IF (Tabcnt > Tabmax) THEN
      !     more tables exist than we have space for
      Retcod = 1
      Tabcnt = Tabmax
   END IF

   IF (Retcod >= 0) THEN
      !     get label record
      lind = wdrcgo(Wdmsfl, lrec)
      pdat = WIbuff(11, lind)
      !     pointer to table names
      lpos = pdat + 2 + (Tabbas - 1) * 7
      DO i = 1, Tabcnt
         WRITE(cbuf16, 99001) WIbuff(lpos, lind), WIbuff(lpos + 1, lind), WIbuff(lpos + 2, lind), &
               & WIbuff(lpos + 3, lind)

         !        + + + OUTPUT FORMATS + + +
         99001 FORMAT(4A4)
         CALL copyc(i16, cbuf1, Tabnam(1, i))
         Tabid(i) = WIbuff(lpos + 4, lind)
         Tabdim(i) = WIbuff(lpos + 5, lind)
         Pdatvl(i) = WIbuff(lpos + 6, lind)
         lpos = lpos + 7
      END DO
   END IF

END SUBROUTINE wdtbsu


SUBROUTINE wtbcod(Xflds, Nrow, Xspa, Xlen, Xtyp, Xcol, Tbcbuf, Mxtbtl, Tbrbuf, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert data from full screen buffer into WDM internal format

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Xflds
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Xspa
   INTEGER, DIMENSION(Xflds), INTENT(IN) :: Xlen
   CHARACTER(1), INTENT(IN), DIMENSION(Xflds) :: Xtyp
   INTEGER, INTENT(IN), DIMENSION(Xflds) :: Xcol
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(IN) :: Tbcbuf
   INTEGER, INTENT(IN) :: Mxtbtl
   REAL, INTENT(OUT), DIMENSION(Mxtbtl) :: Tbrbuf
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  XFLDS  - Number of fields in table
   !  NROW   - Number of rows in table
   !  XSPA   - Number of columns of table data(fields adjusted for size)
   !  XLEN   - Length of each field
   !  XTYP   - Type(I,R,C,D,A) of each field
   !  XCOL   - Starting column for each field
   !  TBCBUF - Buffer containing output from full screen routine
   !  MXTBTL - Size of buffer to put data in WDM internal format
   !  TBRBUF - Buffer to put data in WDM internal format
   !  RETCOD - Return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: ctmp
   REAL(KIND=REAL64) :: dtmp
   INTEGER :: i, itmp, j, k, k1, k2, kx, lcol, tbrpos
   REAL :: rtmp
   REAL, DIMENSION(2) :: rtmpx

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rtmpx, itmp), (rtmpx, dtmp), (rtmpx, rtmp)

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: chrint

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tbrpos = 0
   Retcod = 0
   !  loop to convert rows
   i = 0
   100 i = i + 1
   !  loop to convert fields
   j = 0
   200 j = j + 1
   lcol = Xcol(j)
   IF (Xtyp(j) == "I") THEN
      !     integer field
      itmp = chrint(Xlen(j), Tbcbuf(lcol, i))
      tbrpos = tbrpos + 1
      Tbrbuf(tbrpos) = rtmpx(1)
   ELSE IF (Xtyp(j) == "R") THEN
      !     decimal field
      rtmp = chrdec(Xlen(j), Tbcbuf(lcol, i))
      tbrpos = tbrpos + 1
      Tbrbuf(tbrpos) = rtmpx(1)
   ELSE IF (Xtyp(j) == "D") THEN
      !     double precision field
      dtmp = chrdpr(Xlen(j), Tbcbuf(lcol, i))
      tbrpos = tbrpos + 1
      Tbrbuf(tbrpos) = rtmpx(1)
      tbrpos = tbrpos + 1
      Tbrbuf(tbrpos) = rtmpx(2)
   ELSE
      !     character field
      k = 0
      Loop_1_1: DO
         k1 = lcol + k
         k2 = lcol + k + 3
         k = k + 4
         IF (k > Xlen(j)) k2 = lcol + Xlen(j) - 1
         WRITE(ctmp, 99002)(Tbcbuf(kx, i), kx = k1, k2)

         !        + + + OUTPUT FORMATS + + +
         99002 FORMAT(4A1)
         READ(ctmp, 99001) itmp

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(a4)
         tbrpos = tbrpos + 1
         Tbrbuf(tbrpos) = rtmpx(1)
         IF (k >= Xlen(j)) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (j < Xflds) GOTO 200
   IF (i < Nrow .AND. tbrpos < Mxtbtl - Xspa) GOTO 100

END SUBROUTINE wtbcod


SUBROUTINE wtbdcd(Xflds, Nrow, Xspa, Xlen, Xtyp, Xcol, Tbrbuf, Mxtbtl, Tbcbuf, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert data from WDM internal format into full screen buffer

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Xflds
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Xspa
   INTEGER, DIMENSION(Xflds), INTENT(IN) :: Xlen
   CHARACTER(1), INTENT(IN), DIMENSION(Xflds) :: Xtyp
   INTEGER, INTENT(IN), DIMENSION(Xflds) :: Xcol
   REAL, INTENT(IN) :: Tbrbuf
   INTEGER, INTENT(IN) :: Mxtbtl
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(OUT) :: Tbcbuf
   INTEGER, INTENT(OUT) :: Retcod
   DIMENSION Tbrbuf(Mxtbtl)

   !  + + + ARGUMENT DEFINITIONS + + +
   !  XFLDS  - Number of fields in table
   !  NROW   - Number of rows in table
   !  XSPA   - Number of columns of table data(fields adjusted for size)
   !  XLEN   - Length of each field
   !  XTYP   - Type(I,R,C,D,A) of each field
   !  XCOL   - Starting column for each field
   !  TBRBUF - Buffer containing data in WDM internal format
   !  MXTBTL - Size of buffer to containing data in WDM internal format
   !  TBCBUF - Buffer to put data for full screen routine
   !  RETCOD - Return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: ctmp
   REAL(KIND=REAL64) :: dtmp
   INTEGER :: i, itmp, j, just, k, k1, k2, kx, lcol, tbrpos
   REAL :: rtmp
   REAL, DIMENSION(2) :: rtmpx

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rtmpx, itmp), (rtmpx, dtmp), (rtmpx, rtmp)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL decchr, dprchr, intchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   just = 0
   tbrpos = 0
   Retcod = 0
   !  loop to convert rows
   i = 0
   100 i = i + 1
   !  loop to convert fields
   j = 0
   200 j = j + 1
   lcol = Xcol(j)
   IF (Xtyp(j) == "I") THEN
      !     integer field
      tbrpos = tbrpos + 1
      rtmpx(1) = Tbrbuf(tbrpos)
      CALL intchr(itmp, Xlen(j), just, k, Tbcbuf(lcol, i))
   ELSE IF (Xtyp(j) == "R") THEN
      !     decimal field
      tbrpos = tbrpos + 1
      rtmpx(1) = Tbrbuf(tbrpos)
      CALL decchr(rtmp, Xlen(j), just, k, Tbcbuf(lcol, i))
   ELSE IF (Xtyp(j) == "D") THEN
      !     double precision field
      tbrpos = tbrpos + 1
      rtmpx(1) = Tbrbuf(tbrpos)
      tbrpos = tbrpos + 1
      rtmpx(2) = Tbrbuf(tbrpos)
      CALL dprchr(dtmp, Xlen(j), just, k, Tbcbuf(lcol, i))
   ELSE
      !     character field
      k = 0
      Loop_1_1: DO
         tbrpos = tbrpos + 1
         rtmpx(1) = Tbrbuf(tbrpos)
         k1 = lcol + k
         k2 = lcol + k + 3
         k = k + 4
         IF (k > Xlen(j)) k2 = lcol + Xlen(j) - 1
         WRITE(ctmp, 99002) itmp

         !        + + + OUTPUT FORMATS + + +
         99002 FORMAT(a4)
         READ(ctmp, 99001)(Tbcbuf(kx, i), kx = k1, k2)

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(4A1)
         IF (k >= Xlen(j)) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (j < Xflds) GOTO 200
   IF (i < Nrow .AND. tbrpos < Mxtbtl - Xspa) GOTO 100

END SUBROUTINE wtbdcd


SUBROUTINE wtbput(Wdmsfl, Dsn, Tabnam, Tabind, Datflg, Frow, Nrow, Fspa, Nspa, Tbrbuf, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  put WDM table data into WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(16), INTENT(IN) :: Tabnam
   INTEGER, INTENT(IN) :: Tabind
   INTEGER, INTENT(IN) :: Datflg
   INTEGER, INTENT(IN) :: Frow
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Fspa
   INTEGER, INTENT(IN) :: Nspa
   REAL, INTENT(IN), DIMENSION(Nspa, Nrow) :: Tbrbuf
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Watershed data management file unit number
   !  DSN    - table data-set number
   !  TABNAM - table name
   !  TABIND - table indentifier number
   !  DATFLG - data type
   !  1 - main table
   !  2 - extension
   !  FROW   - first row to start writing
   !  NROW   - number of rows of data to write
   !  FSPA   - first data space to start writing
   !  NSPA   - space for data in each row
   !  TBRBUF - buffer for data to write onto WDM file
   !  RETCOD - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aspa, cpos, crow, dind, dpos, drec, gpos, grow, idum, lind, lpos, lrec, lrow, lspa, &
         & pdat, tabdim, tabid, tabptr, tbcnt, tgrppt, trow, tspa, xspa

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdmodt, wdptsp, wdrcup, wdtbfn, wtbdsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  check table data set info and get table info
   CALL wdtbfn(Wdmsfl, Dsn, Tabind, Tabnam, tbcnt, lrec, tgrppt, idum, Retcod)

   IF (Retcod == 0) THEN
      !     get label
      lind = wdrcgo(Wdmsfl, lrec)
      !     pointer to groups
      pdat = WIbuff(11, lind)
      !     point to our group
      lpos = pdat + 2 + (tgrppt - 1) * 7
      !     where does the table start
      tabid = WIbuff(lpos + 4, lind)
      tabdim = WIbuff(lpos + 5, lind)
      tabptr = WIbuff(lpos + 6, lind)
      CALL wdptsp(tabptr, drec, dpos)
      CALL wtbdsp(tabdim, idum, trow, tspa, aspa)
      IF (Frow > 0 .AND. Fspa > 0) THEN
         !        are we putting the whole main table or extension
         lrow = Frow + Nrow - 1
         lspa = Fspa + Nspa - 1
         IF (Datflg == 1) THEN
            !           main table
            xspa = tspa
            !             more than whole table
            IF (trow < lrow .OR. tspa < lspa) Retcod = -30
         ELSE
            !           extension table
            xspa = aspa
            !             more than whole extension
            IF (aspa < lspa .OR. lrow > 1) Retcod = -31
         END IF
      ELSE
         !        problems with row/space specs
         Retcod = -33
      END IF
   END IF

   IF (Retcod == 0) THEN
      !     check data header
      dind = wdrcgo(Wdmsfl, drec)
      IF (tabid/=WIbuff(dpos, dind) .OR. tabdim/=WIbuff(dpos + 1, dind)) THEN
         !        big problem, data header doesnt match
         Retcod = -32
      ELSE
         !        skip to data values
         dpos = dpos + 2
         !           skip to main table
         IF (Datflg == 1) dpos = dpos + aspa

         crow = 1
         cpos = 0
         grow = 1
         gpos = 0
         Loop_1_1: DO
            !           loop to fill in data values
            Retcod = 0
            IF (dpos > 512) THEN
               !              update current record
               CALL wdrcup(Wdmsfl, dind)
               !              get next record number
               drec = WIbuff(4, dind)
               !              bring next record into buffer
               dind = wdrcgo(Wdmsfl, drec)
               dpos = dpos - 508
            END IF

            cpos = cpos + 1
            IF (cpos > xspa) THEN
               !              row complete
               crow = crow + 1
               IF (crow > lrow) THEN
                  !                 table complete
                  Retcod = 1
               ELSE
                  !                 begin next row
                  cpos = 1
               END IF
            END IF
            IF (crow < Frow .OR. cpos < Fspa .OR. cpos > lspa) THEN
               !              skip this one
               IF (Retcod/=1) Retcod = -1
            END IF
            IF (Retcod == 0) THEN
               !              get ready to write the next value
               gpos = gpos + 1
               IF (gpos > Nspa) THEN
                  gpos = 1
                  grow = grow + 1
               END IF
               WRbuff(dpos, dind) = Tbrbuf(gpos, grow)
            END IF
            dpos = dpos + 1
            IF (Retcod > 0) THEN
               !              reset return code for the outsize world
               Retcod = 0
               !              save last data record
               CALL wdrcup(Wdmsfl, dind)
               !              set dataset modification date attribute
               CALL wdmodt(Wdmsfl, Dsn)
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE wtbput


SUBROUTINE wtbget(Wdmsfl, Dsn, Tabnam, Tabind, Datflg, Frow, Nrow, Fspa, Nspa, Tbrbuf, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get the main table data

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(16), INTENT(IN) :: Tabnam
   INTEGER, INTENT(IN) :: Tabind
   INTEGER, INTENT(IN) :: Datflg
   INTEGER, INTENT(IN) :: Frow
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Fspa
   INTEGER, INTENT(IN) :: Nspa
   REAL, INTENT(OUT), DIMENSION(Nspa, Nrow) :: Tbrbuf
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Watershed data management file unit number
   !  DSN    - table data-set number
   !  TABNAM - table name
   !  TABIND - table indentifier number
   !  DATFLG - data type
   !  1 - main table
   !  2 - extension
   !  FROW   - first row of data to read from
   !  NROW   - number of rows of data to read
   !  FSPA   - first data space to read from
   !  NSPA   - space for data in each row
   !  TBRBUF - buffer for data to get from WDM file
   !  RETCOD - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aspa, cpos, crow, dind, dpos, drec, gpos, grow, idum, lind, lpos, lrec, lrow, lspa, &
         & pdat, tabdim, tabid, tabptr, tbcnt, tgrppt, trow, tspa, xspa

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp, wdtbfn, wtbdsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  check table data set info and get table info
   CALL wdtbfn(Wdmsfl, Dsn, Tabind, Tabnam, tbcnt, lrec, tgrppt, idum, Retcod)

   IF (Retcod == 0) THEN
      !     get label
      lind = wdrcgo(Wdmsfl, lrec)
      !     pointer to groups
      pdat = WIbuff(11, lind)
      !     point to our group
      lpos = pdat + 2 + (tgrppt - 1) * 7
      !     where does the table start
      tabid = WIbuff(lpos + 4, lind)
      tabdim = WIbuff(lpos + 5, lind)
      tabptr = WIbuff(lpos + 6, lind)
      CALL wdptsp(tabptr, drec, dpos)
      CALL wtbdsp(tabdim, idum, trow, tspa, aspa)
      IF (Frow > 0 .AND. Fspa > 0) THEN
         !        are we getting the whole main table or extension
         lrow = Frow + Nrow - 1
         lspa = Fspa + Nspa - 1
         IF (Datflg == 1) THEN
            !           main table
            xspa = tspa
            !             want more than whole table
            IF (trow < lrow .OR. tspa < lspa) Retcod = -30
         ELSE
            !           extension table
            xspa = aspa
            !             want more than whole extension
            IF (aspa < lspa .OR. lrow > 1) Retcod = -31
         END IF
      ELSE
         !        problems with row/space specs
         Retcod = -33
      END IF
   END IF

   IF (Retcod == 0) THEN
      !     check data header
      dind = wdrcgo(Wdmsfl, drec)
      IF (tabid/=WIbuff(dpos, dind) .OR. tabdim/=WIbuff(dpos + 1, dind)) THEN
         !        big problem, data header doesnt match
         Retcod = -32
      ELSE
         !        skip to data values
         dpos = dpos + 2
         !           skip to main table
         IF (Datflg == 1) dpos = dpos + aspa

         crow = 1
         cpos = 0
         grow = 1
         gpos = 0
         Loop_1_1: DO
            !           loop to get data values
            Retcod = 0
            IF (dpos > 512) THEN
               !              get next record number
               drec = WIbuff(4, dind)
               !              bring next record into buffer
               dind = wdrcgo(Wdmsfl, drec)
               dpos = dpos - 508
            END IF

            cpos = cpos + 1
            IF (cpos > xspa) THEN
               !              row complete
               crow = crow + 1
               IF (crow > lrow) THEN
                  !                 table complete
                  Retcod = 1
               ELSE
                  !                 begin next row
                  cpos = 1
               END IF
            END IF
            IF (crow < Frow .OR. cpos < Fspa .OR. cpos > lspa) THEN
               !              skip this one
               IF (Retcod/=1) Retcod = -1
            END IF
            IF (Retcod == 0) THEN
               !              get ready to read the next value
               gpos = gpos + 1
               IF (gpos > Nspa) THEN
                  gpos = 1
                  grow = grow + 1
               END IF
               Tbrbuf(gpos, grow) = WRbuff(dpos, dind)
            END IF
            dpos = dpos + 1
            IF (Retcod > 0) THEN
               !              reset return code for the outsize world
               Retcod = 0
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE wtbget


SUBROUTINE wdtbdl(Wdmsfl, Dsn, Tabnam, Tabind, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  delete WDM table from WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(16), INTENT(IN) :: Tabnam
   INTEGER, INTENT(IN) :: Tabind
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Table data-set number
   !  TABNAM - Table data-set name
   !  TABIND - Table identifier
   !  RETCOD - Return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aspa, i, j, jp1, jp2, ldatvl, lind, lpos, lrec, nrow, pdat, pdatvl, pos1, pos2, &
         & rec1, rec2, recn, recx, rin1, rin2, tabcnt, tabdim, tgrppt, tind, totspa, tspa

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl, wdrcdl, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdmodt, wdptsp, wdrcup, wdtbfn, wtbdsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  check data set existance, get record
   CALL wdtbfn(Wdmsfl, Dsn, Tabind, Tabnam, tabcnt, lrec, tgrppt, nrow, Retcod)

   IF (Retcod/=1) THEN
      !     problems, table not found, abort delete
      !     do delete
      lind = wdrcgo(Wdmsfl, lrec)
      i = 11
      pdat = WIbuff(i, lind)
      !     determine label position of table to delete
      lpos = pdat + 2 + 7 * (tgrppt - 1)
      !     determine start of data to delete
      pdatvl = WIbuff(lpos + 6, lind)
      !     get start of data to copy over
      CALL wdptsp(pdatvl, rec1, pos1)
      rin1 = wdrcgo(Wdmsfl, rec1)
      IF (tgrppt < tabcnt) THEN
         !        get start of data to move
         lpos = pdat + 2 + 7 * (tgrppt)
         ldatvl = WIbuff(lpos + 6, lind)
         CALL wdptsp(ldatvl, rec2, pos2)
         rin2 = wdrcgo(Wdmsfl, rec2)
         !        deleting table in middle of dsn
         DO i = tgrppt, tabcnt - 1
            !           be sure label in memory
            lind = wdrcgo(Wdmsfl, lrec)
            !           move label
            lpos = pdat + 2 + 7 * (i - 1)
            DO j = 1, 7
               jp1 = lpos + j - 1
               jp2 = jp1 + 7
               WIbuff(jp1, lind) = WIbuff(jp2, lind)
            END DO
            tabdim = WIbuff(lpos + 5, lind)
            !           get total space to move this table
            CALL wtbdsp(tabdim, tind, nrow, tspa, aspa)
            totspa = aspa + tspa * nrow + 2
            !           calc new start of the data for this table
            pdatvl = wdptcl(rec1, pos1)
            !           change pointer to data for table being moved
            WIbuff(lpos + 6, lind) = pdatvl
            !           update label rercord
            CALL wdrcup(Wdmsfl, lind)
            !           move data, copy next table onto space of deleted table
            DO j = 1, totspa
               WIbuff(pos1, rin1) = WIbuff(pos2, rin2)
               pos1 = pos1 + 1
               IF (pos1 > 512) THEN
                  !                 end of record, save record completed
                  CALL wdrcup(Wdmsfl, rin1)
                  !                 get next record
                  pos1 = 5
                  rec1 = WIbuff(4, rin1)
                  rin1 = wdrcgo(Wdmsfl, rec1)
               END IF
               pos2 = pos2 + 1
               IF (pos2 > 512) THEN
                  !                 end of record
                  pos2 = 5
                  rec2 = WIbuff(4, rin2)
                  rin2 = wdrcgo(Wdmsfl, rec2)
               END IF
            END DO
         END DO
      END IF
      !     clean out rest of current record
      DO i = pos1, 512
         WIbuff(i, rin1) = 0
      END DO
      CALL wdrcup(Wdmsfl, rin1)
      recn = WIbuff(4, rin1)
      IF (recn > 0) THEN
         Loop_1_1: DO
            !           delete any additional records
            !           get rec to delete
            rin1 = wdrcgo(Wdmsfl, recn)
            !           get next rec numb(if any)
            recx = WIbuff(4, rin1)
            !           delete the record
            i = wdrcdl(Wdmsfl, recn)
            recn = recx
            IF (recn == 0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF

      !     be sure label in memory
      lind = wdrcgo(Wdmsfl, lrec)
      !     delete label at TABCNT
      lpos = pdat + 2 + 7 * (tabcnt - 1)
      DO i = 1, 7
         WIbuff(lpos, lind) = 0
         lpos = lpos + 1
      END DO

      tabcnt = tabcnt - 1
      WIbuff(pdat, lind) = tabcnt
      pdatvl = wdptcl(rec1, pos1)
      WIbuff(pdat + 1, lind) = pdatvl
      !     update label rercord
      CALL wdrcup(Wdmsfl, lind)
      !     set dataset modification date attribute
      CALL wdmodt(Wdmsfl, Dsn)
   END IF

END SUBROUTINE wdtbdl


SUBROUTINE wtbcln(Nflds, Flen, Scol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Adjust starting columns for table template fields, if necessary.
   !  If a table is more than 80 characters wide, the starting columns
   !  are likely to be missing or dummy values.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nflds
   INTEGER, INTENT(IN), DIMENSION(Nflds) :: Flen
   INTEGER, INTENT(INOUT), DIMENSION(Nflds) :: Scol

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NFLDS  - number of fields in the table
   !  FLEN   - array of field lengths
   !  SCOL   - array of starting columns

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ipos

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  check first field
   !       invalid value
   IF (Scol(1) <= 0) Scol(1) = 1

   IF (Nflds > 1) THEN
      !     check remaining fields
      ipos = Scol(1)
      DO i = 2, Nflds
         !        check starting columns for each field
         ipos = Scol(i - 1) + Flen(i - 1)
         !           starting column not large enough
         IF (ipos > Scol(i)) Scol(i) = ipos
      END DO
   END IF

END SUBROUTINE wtbcln


SUBROUTINE wdtbcg(Messfl, Wdmsfl, Sclu, Sgrp, Tmesfl, Tclu, Tgrp, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get WDM table template cluster and group number from message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(OUT) :: Tmesfl
   INTEGER, INTENT(INOUT) :: Tclu
   INTEGER, INTENT(INOUT) :: Tgrp
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - fortran unit number of ANNIE message file
   !  WDMSFL - fortran unit number of wdm data file
   !  SCLU   - screen cluster of wdm table to check
   !  SGRP   - group of wdm table to check
   !  TMESFL - unit number of message file with table template
   !  TCLU   - Message file cluster containing table template
   !  TGRP   - Group number containing table template
   !  RETCOD - return code, -22 if template not found

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: donfg

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdckdt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Tclu = Sclu
   Tgrp = Sgrp
   Tmesfl = 0

   Retcod = 0
   donfg = 0
   Loop_1_1: DO

      IF (wdckdt(Wdmsfl, Tclu) == 9) THEN
         !        table template stored with data
         Tmesfl = Wdmsfl
         donfg = 1
      ELSE IF (wdckdt(Messfl, Tclu) == 9) THEN
         !        template stored with application message file
         Tmesfl = Messfl
         donfg = 1
      ELSE IF (Tclu == 8 .AND. Tgrp == 29) THEN
         !        look for table template somewhere else
         Tclu = 20
         Tgrp = 1
         WRITE(99, *) "changing from 8/29 to 20/1 for table template"
      ELSE IF (Tclu == 122 .AND. Tgrp == 1) THEN
         !        look for table template somewhere else
         Tclu = 20
         Tgrp = 1
         WRITE(99, *) "changing from 122/1 to 20/1 for table template"
      ELSE
         !        table template is missing
         donfg = 1
         Retcod = -22
      END IF
      IF (donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wdtbcg
