!

SUBROUTINE prwmte(Wdmsfl, Sucifl, Dsn, Lsdat, Ledat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Export timeseries data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, DIMENSION(6), INTENT(IN) :: Lsdat
   INTEGER, DIMENSION(6), INTENT(IN) :: Ledat

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  SUCIFL - Fortran unit number of sequential file
   !  DSN    - dataset containing timeseries data to export
   !  LSDAT  - export start date
   !  LEDAT  - export end date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addafg, badjfg, curbks, curcmp, curpos, curqua, currec, curtst, curtun, donfg, &
         dsfrec, egpfg, gpflg, gpind, gposen, i1, j, j1, j2, lgrpfg, ltspt, numskp, oldnov, &
         retcod, rind, tgroup, tstep, tunit
   INTEGER, DIMENSION(6) :: bledat, blsdat, curdat, gpedat, gpsdat, tdat
   INTEGER(KIND=INT32) :: curcnt, curnov, nval, tmpnov
   REAL :: curval, ltolr, ltsfil, preval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdfx, timdif, wbcwsp, wdatcp, wdskbk, wtegrp, wtfndg, wtskvx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   gpflg = 1
   addafg = 0
   badjfg = 0
   lgrpfg = 0

   !  output data start/end record with date
   WRITE(Sucifl, 99001) Lsdat, Ledat

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT("  DATA       STARTS: ", i4, 5(1X, i2), "  ENDS: ", i4, 5(1X, i2))

   !  get dummy nval, units and timestep
   CALL timdfx(Lsdat, Ledat, nval, tunit, tstep)

   !  get info about timser dsn
   CALL wtfndg(Wdmsfl, Dsn, gpflg, Lsdat, tstep, tunit, nval, dsfrec, ltsfil, tgroup, ltolr, &
         ltspt, gpind, gposen, gpsdat, tdat, retcod)

   CALL wdatcp(Lsdat, curdat)
   CALL wdatcp(Lsdat, tdat)
   gpind = gpind - 1
   !  group loop
   100 gpind = gpind + 1
   WRITE(99, *) "group loop", gpind
   !  find out the end of the group
   CALL wtegrp(gpsdat, tgroup, gpedat)
   IF (gpind == gposen) THEN
      !     last group, dont dump too far
      CALL wdatcp(Ledat, gpedat)
      lgrpfg = 1
      WRITE(99, *) "last group", Ledat
   END IF
   !  skip as required within group, dont need VBTIME because
   !  ADDAFG is 0
   CALL wtskvx(Wdmsfl, gpind, gpsdat, tdat, dsfrec, ltsfil, tgroup, badjfg, addafg, addafg, &
         currec, curbks, curpos, curnov, curval, preval, curtst, curtun, curcmp, curqua, &
         curcnt, curdat, retcod, blsdat, bledat)
   IF (retcod == -10) THEN
      !     missing group in span of data, write missing val
      curqua = 31
      WRITE(Sucifl, 99002) gpsdat, tgroup, i1, curqua, i1, i1, ltsfil
      CALL wdatcp(gpedat, gpsdat)
      CALL wdatcp(gpedat, tdat)
   ELSE
      !     be sure wdmsfl record in memory
      rind = wdrcgo(Wdmsfl, currec)

      !     loop to write out requested values

      150 egpfg = timchk(bledat, gpedat)

      IF (lgrpfg == 1 .AND. egpfg <= 0) THEN
         !        end of last group, recalc number of values
         oldnov = curnov
         CALL timdif(curdat, gpedat, curtun, curtst, j)
         curnov = j + curcnt - 1
         IF (oldnov/=curnov) THEN
            WRITE(99, *) "adjust curnov", oldnov
            WRITE(99, *) "           to", curnov
         END IF
      END IF

      tmpnov = curnov - curcnt + 1

      IF (tmpnov > 0) THEN
         !        values to write, do it
         IF (curcmp == 1) THEN
            !           compressed format
            WRITE(Sucifl, 99002) curdat, curtun, curtst, curqua, tmpnov, curcmp, &
                  WRbuff(curpos, rind)
         ELSE
            !           uncompressed format
            j1 = curcnt
            j2 = j1 + 1
            donfg = 0
            Loop_1_1: DO
               IF (j2 >= curnov) THEN
                  donfg = 1
                  j2 = curnov
               END IF
               IF (j1 == curcnt) THEN
                  !                 first write
                  WRITE(Sucifl, 99002) curdat, curtun, curtst, curqua, tmpnov, curcmp, &
                        (WRbuff(j, rind), j = curbks + j1, curbks + j2)
               ELSE
                  WRITE(Sucifl, 99003)(WRbuff(j, rind), j = curbks + j1, curbks + j2)
                  99003 FORMAT(3X, 6(1PG12.6))
               END IF
               j1 = j2 + 1
               j2 = j1 + 5
               IF (donfg/=0) EXIT Loop_1_1
            END DO Loop_1_1

         END IF
      END IF

      CALL wdatcp(bledat, curdat)
      IF (egpfg > 0) THEN
         !        get next block
         numskp = 2
         IF (curcmp == 0) numskp = curnov + 1
         CALL wdskbk(Wdmsfl, numskp, currec, curbks)
         curpos = curbks + 1
         !        be sure record is in buffer
         rind = wdrcgo(Wdmsfl, currec)
         !        split up bcw
         CALL wbcwsp(WIbuff(curbks, rind), curnov, curtst, curtun, curcmp, curqua)
         !        calc new end of block
         CALL timadd(curdat, curtun, curtst, curnov, bledat)
         curcnt = 1
      ELSE
         !        we are at end of group
         CALL wdatcp(gpedat, gpsdat)
         CALL wdatcp(gpedat, tdat)
      END IF
      IF (egpfg > 0) GOTO 150
   END IF
   IF (gpind < gposen) GOTO 100

   !  output end record
   WRITE(Sucifl, 99004)
   99004 FORMAT(2X, "END DATA")
   !2010 FORMAT (4X,I4,5I3,3X,3I3,I6,I3,7X,2(1PG12.5))
   !2020 FORMAT (3X,6(1PG12.5))
   99002 FORMAT(4X, i4, 5I3, 3X, 3I3, i6, i3, 7X, 2(1PG12.6))

END SUBROUTINE prwmte


SUBROUTINE prwmxe(Messfl, Wdmsfl, Sucifl, Dsn)
   USE hspf_table_label_state, ONLY: tabmx, &
         tabcnt, &
         tabid, &
         tabdim, &
         pdatvl, &
         tabnam
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXTROW = 300, MXTLEN = MXTROW * 20

   !  + + + PURPOSE + + +
   !  Export table datasets.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  WDMSFL - Fortran unit number of WDM file
   !  SUCIFL - Fortran unit number of sequential file
   !  DSN    - dataset containing timeseries data to export

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(3), SAVE :: bk3, cstar

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aclu, aflds, agrp, aspa, bcword, bflds, bspa, cont, datflg, dpos, drec, ffld, flen, &
         fspa, glen, i, i1, i3, i80, id, iexist, ifld, ipos, itbl, j, lclu, len, lgrp, &
         lmesfl, mlen, mxpos, ncol, next, nrow, olen, retcod, tabind, tclu, tflds, tgrp, tspa
   INTEGER, DIMENSION(30) :: acol, alen, tcol, tlen
   INTEGER, DIMENSION(4) :: anum, tnum, xnum
   CHARACTER(1), DIMENSION(30) :: atyp, ttyp
   CHARACTER(1) :: blnk
   CHARACTER(16) :: ctbnam, mtbnam
   CHARACTER(1), DIMENSION(2) :: mfid
   REAL, DIMENSION(MXTLEN) :: rbuff
   CHARACTER(1), DIMENSION(80, MXTROW) :: tbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA bk3, cstar/" ", " ", " ", "*", "*", "*"/

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, chrchr, chrins, wdnxdv, wdprps, wdtbcg, wdtbsp, wdtbsu, wmsbcs, wmsgte, &
         wmsidp, wmsqck, wtbcln, wtbdcd, wtbdsp, wtbget, wtbisp, wtbspa, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3
   i80 = 80
   blnk = " "

   !  fill label common block
   i = 1
   CALL wdtbsu(Wdmsfl, Dsn, TABMX, i, TAbcnt, TAbnam, TAbid, TAbdim, PDatvl, retcod)

   IF (retcod >= 0) THEN
      !     export all tables in this data set
      itbl = 0
      Loop_1_3: DO
         !        export next table
         itbl = itbl + 1
         IF (itbl <= TAbcnt) THEN
            !           export next table, determine index, rows, col space, ext space
            CALL wtbdsp(TAbdim(itbl), tabind, nrow, ncol, next)
            IF (tabind > 0) THEN
               !              table exists, split out template cluster/group
               CALL wtbisp(TAbid(itbl), mfid, tclu, tgrp)
               !              get actual location of table data set template
               CALL wdtbcg(Messfl, Wdmsfl, tclu, tgrp, lmesfl, lclu, lgrp, retcod)
               IF (retcod/=0) THEN
                  !                 table exists, but cant find template
                  retcod = -29
                  iexist = 0
                  WRITE(99, 99008) tclu, tgrp, tabind
                  99008 FORMAT("Table template missing (CLU=", i5, " GRP=", i5, &
                        " for table index", i5)
               ELSE
                  iexist = 1
               END IF
            ELSE
               !              table does not exist
               iexist = 0
            END IF
         END IF
         IF (iexist > 0) THEN
            !           table exists to export, save current table name
            i = 16
            CALL carvar(i, TAbnam(1, itbl), i, ctbnam)
            !           get screen template info
            CALL wdtbsp(lmesfl, lclu, lgrp, mtbnam, tflds, ttyp, tlen, tcol, tspa, tnum, aclu, &
                  agrp, aflds, atyp, alen, acol, aspa, anum, retcod)
            IF (ctbnam == mtbnam) THEN
               !              names match, export name, index, other info header
               WRITE(Sucifl, 99001)(TAbnam(i, itbl), i = 1, 16), tabind, mfid, lclu, lgrp, nrow

               !              + + + OUTPUT FORMATS + + +
               99001 FORMAT("  DATA  name: ", 16A1, "  ind ", i4, "  mid  ", 2A1, "  clu ", i4, &
                     "  grp ", i4, "  nrw ", i4)
               IF (agrp > 0) THEN
                  !                 associated table data exists
                  datflg = 2
                  !                 may need to adjust column numbers
                  CALL wtbcln(aflds, alen, acol)
                  !                 export associated data
                  WRITE(Sucifl, 99002)
                  99002 FORMAT("    EXTENSION DATA")
                  !                 80 char buffers at a time
                  ifld = 1
                  mxpos = 80
                  ffld = 1
                  fspa = 1
                  Loop_2_1: DO
                     !                    see if this field will fit in buffer
                     ipos = acol(ifld) + alen(ifld) - 1
                     IF (ipos > mxpos .OR. ifld == aflds) THEN
                        !                       not enough room in buffer or end of fields,
                        !                       get a block of associated data
                        IF (ipos > mxpos .AND. ifld > ffld) THEN
                           !                          dont include this fields space
                           ifld = ifld - 1
                        ELSE IF (ipos > mxpos) THEN
                           !                          field will not fit in buffer
                           WRITE(99, 99010) ctbnam, tabind, ifld
                           alen(ifld) = 80
                        END IF
                        bflds = ifld - ffld + 1
                        !                       determine space for this buffer of data
                        CALL wtbspa(bflds, atyp(ffld), alen(ffld), bspa, xnum)
                        !                       get this buffer of data
                        CALL wtbget(Wdmsfl, Dsn, ctbnam, tabind, datflg, i1, i1, fspa, bspa, &
                              rbuff, retcod)
                        !                       clear write buffer
                        CALL zipc(i80, blnk, tbuff)
                        !                       decode real buffer into text buffer
                        CALL wtbdcd(bflds, i1, bspa, alen(ffld), atyp(ffld), acol(ffld), rbuff, &
                              MXTLEN, tbuff, retcod)
                        !                       write out extension data to sequential file
                        len = lenstr(i80, tbuff)
                        WRITE(Sucifl, 99006)(tbuff(i, 1), i = 1, len)
                        IF (ipos > mxpos) THEN
                           !                          more table to process, update positions in
                           ! table
                           ffld = ifld + 1
                           fspa = fspa + bspa
                           mxpos = acol(ffld) + 80 - 1
                        END IF
                     END IF
                     !                    increment field number
                     ifld = ifld + 1
                     IF (ifld > aflds) THEN
                        !                       end of extension data
                        WRITE(Sucifl, 99003)
                        99003 FORMAT("    END EXTENSION DATA")
                        EXIT Loop_2_1
                     END IF
                  END DO Loop_2_1
               END IF
               !              now do main table
               datflg = 1
               !              may need to adjust column numbers
               CALL wtbcln(tflds, tlen, tcol)
               !              export main data
               WRITE(Sucifl, 99004)
               99004 FORMAT("    MAIN DATA")
               !              for main table, output headers
               id = 16
               CALL wmsidp(lmesfl, lclu, lgrp, id, drec, dpos)
               !              back up one position
               CALL wdprps(lmesfl, drec, dpos, i)
               !              now get block control word from start of data
               CALL wdnxdv(lmesfl, drec, dpos, bcword)
               !              split block control word to determine total length
               CALL wmsbcs(bcword, i, i, i, flen)
               mlen = 0
               glen = 0
               Loop_2_2: DO
                  !                 get a record of text from WDM file
                  CALL wmsgte(lmesfl, flen, i80, drec, dpos, glen, mlen, olen, tbuff, cont)
                  !                 insert '***' string to indicate comment line
                  ipos = strfnd(i80, tbuff, i3, bk3)
                  IF (ipos == 0) THEN
                     !                    blank space not found, create them
                     DO i = 1, i3
                        CALL chrins(i80, i1, cstar(i), tbuff)
                     END DO
                  ELSE
                     !                    insert '***' at available blank space
                     CALL chrchr(i3, cstar, tbuff(ipos, 1))
                  END IF
                  IF (olen <= 77) THEN
                     !                    increase output length to adjust for '***' added
                     olen = olen + 3
                  ELSE
                     !                    max of 80 for length
                     olen = 80
                  END IF
                  !                 output to file
                  WRITE(Sucifl, 99006)(tbuff(i, 1), i = 1, olen)
                  IF (cont/=1) THEN
                     !                    80 char buffers at a time
                     ifld = 1
                     mxpos = 80
                     ffld = 1
                     fspa = 1
                     DO
                        !                       see if this field will fit in buffer
                        ipos = tcol(ifld) + tlen(ifld) - 1
                        IF (ipos > mxpos .OR. ifld == tflds) THEN
                           !                          not enough room in buffer or end of fields,
                           !                          get a block of main data
                           IF (ipos > mxpos .AND. ifld > ffld) THEN
                              !                             dont include this fields space
                              ifld = ifld - 1
                           ELSE IF (ipos > mxpos) THEN
                              !                             field will not fit in buffer
                              WRITE(99, 99010) ctbnam, tabind, ifld
                              tlen(ifld) = 80
                           END IF
                           bflds = ifld - ffld + 1
                           !                          determine space for this buffer of data
                           CALL wtbspa(bflds, ttyp(ffld), tlen(ffld), bspa, xnum)
                           !                          get this buffer of data
                           CALL wtbget(Wdmsfl, Dsn, ctbnam, tabind, datflg, i1, nrow, fspa, bspa, &
                                 rbuff, retcod)
                           !                          clear write buffer
                           CALL zipc(i80 * nrow, blnk, tbuff)
                           !                          decode real buffer into text buffer
                           IF (ffld > 1) THEN
                              !                             info beyond 1st 80 chars, need to adjust
                              ! starting columns
                              DO j = bflds, 1, -1
                                 !                                subtract starting column of 1st
                                 ! field from all fields
                                 tcol(ffld + j - 1) = tcol(ffld + j - 1) - tcol(ffld) + 1
                              END DO
                           END IF
                           CALL wtbdcd(bflds, nrow, bspa, tlen(ffld), ttyp(ffld), tcol(ffld), &
                                 rbuff, MXTLEN, tbuff, retcod)
                           !                          write out main data to sequential file
                           DO j = 1, nrow
                              len = lenstr(i80, tbuff(1, j))
                              WRITE(Sucifl, 99006)(tbuff(i, j), i = 1, len)
                           END DO
                           IF (ipos > mxpos) THEN
                              !                             more table to process, update positions
                              ! in table
                              ffld = ifld + 1
                              fspa = fspa + bspa
                              mxpos = tcol(ffld) + 80 - 1
                           END IF
                        END IF
                        !                       increment field number
                        ifld = ifld + 1
                        IF (ifld > tflds) THEN
                           !                          end of main data
                           WRITE(Sucifl, 99005)
                           99005 FORMAT("    END MAIN DATA")
                           !                          end of all data for table
                           WRITE(Sucifl, 99007)
                           99007 FORMAT("  END DATA")
                           EXIT Loop_2_2
                        END IF
                     END DO
                  END IF
               END DO Loop_2_2
            ELSE
               !              names don't match, problem
               retcod = -33
               WRITE(99, 99009) ctbnam, mtbnam, tabind
               99009 FORMAT("Label name ", a16, " template name ", a16, " mismatch, index", i5)
            END IF
         END IF
         IF (itbl >= TAbcnt) EXIT Loop_1_3
      END DO Loop_1_3
   ELSE
      !     summary problems
      WRITE(Sucifl, 99011) Dsn, retcod
      99011 FORMAT("Problem summarizing data-set number", i5, " Return code", i5)
   END IF
   99006 FORMAT(80A1)
   99010 FORMAT("For table index", i5, " field", i3, &
         "could not be completely stored (length set to 80.")

END SUBROUTINE prwmxe


SUBROUTINE prwmde(Wdmsfl, Sucifl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  export DLG type datasets

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for sequential export file
   !  DSN    - dataset number on WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(15), SAVE :: ctype

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(20) :: att1, att2, itype
   INTEGER :: bolen, brtcod, i, i20, id, ilen, ipos, itmp, j, lolen, lrtcod, npts
   REAL, DIMENSION(2400) :: dlgbuf
   CHARACTER(4), DIMENSION(15) :: grname

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ctype/"L", "I", "N", "E", " ", "A", "R", "E", "A", " ", "N", "O", "D", "E", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL wdlget, wdllsu

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i20 = 20

   !  always export all DLG groups
   WRITE(Sucifl, 99002)

   !  + + + OUTPUT FORMATS + + +
   99002 FORMAT("  DATA")
   Loop_1_2: DO
      !     get summary of label
      CALL wdllsu(Wdmsfl, Dsn, i20, lolen, itype, att1, att2, lrtcod)
      IF (lrtcod >= 0) THEN
         !        get data for LOLEN groups
         ilen = 2400
         DO i = 1, lolen
            !           export all groups
            !           header for this group
            ipos = 5 * (itype(i) - 1) + 1
            WRITE(Sucifl, 99003)(ctype(j), j = ipos, ipos + 4), att1(i), att2(i)
            99003 FORMAT("GROUP  TYPE ", 5A1, "   MAJ ATTR", i5, "   MIN ATTR", i5)
            Loop_3_1: DO
               !              get data until BRTCOD= 0
               id = 0
               CALL wdlget(Wdmsfl, Dsn, itype(i), att1(i), att2(i), ilen, id, bolen, dlgbuf, &
                     brtcod)
               IF (id == 1) THEN
                  !                 output internal number, coordinates, and name
                  itmp = INT(dlgbuf(1), KIND=KIND(itmp))
                  IF (bolen > 3) THEN
                     !                    read name from buffer
                     DO j = 1, 15
                        grname(j) = " "
                     END DO
                     DO j = 4, bolen
                        WRITE(grname(j - 3), 99001) dlgbuf(j)

                        !                       + + + INPUT FORMATS + + +
                        99001 FORMAT(a4)
                     END DO
                     !                    output internal number, coords, and name
                     WRITE(Sucifl, 99004) id, bolen, itmp, dlgbuf(2), dlgbuf(3), &
                           (grname(j), j = 1, bolen - 3)
                  ELSE IF (bolen > 1) THEN
                     !                    output internal number and coords
                     WRITE(Sucifl, 99004) id, bolen, itmp, dlgbuf(2), dlgbuf(3)
                  ELSE
                     !                    no coordinates or name
                     WRITE(Sucifl, 99004) id, bolen, itmp
                  END IF
               ELSE IF (id == 2) THEN
                  !                 output number of points and coordinates
                  npts = bolen / 2
                  WRITE(Sucifl, 99004) id, bolen
                  WRITE(Sucifl, 99005)(dlgbuf(j), dlgbuf(j + npts), j = 1, npts)
                  99005 FORMAT(6F12.2)
               END IF
               IF (brtcod == 2) EXIT Loop_3_1
            END DO Loop_3_1
         END DO
      END IF
      IF (lrtcod/=1) THEN
         !        all done, end data
         WRITE(Sucifl, 99006)
         99006 FORMAT("  END DATA")
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2
   99004 FORMAT(i3, i5, i6, 2F12.2, /, 15A4)

END SUBROUTINE prwmde


SUBROUTINE prwmae(Wdmsfl, Sucifl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  export attribute data

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for output file
   !  DSN    - dataset number on WDM file being exported

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(10, 10), SAVE :: cdstyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: atcnt, atind, atlen, attyp, atupd, atuswd, dpos, dptr, drec, dstyp, grcnt, i, i0, &
         i10, ilen, ipos, latind, retcod
   CHARACTER(1), DIMENSION(6) :: atnam
   INTEGER, DIMENSION(10) :: atuse
   CHARACTER(1), DIMENSION(110) :: obuf1
   CHARACTER(110) :: obuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(obuf1, obuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cdstyp/"T", "I", "M", "E", "S", "E", "R", "I", "E", "S", "T", "A", "B", "L", "E", " ", &
         " ", " ", " ", " ", "S", "C", "H", "E", "M", "A", "T", "I", "C", " ", "P", "R", "O", "J"&
         , &
         "E", "C", "T", " ", " ", " ", "V", "E", "C", "T", "O", "R", " ", " ", " ", " ", "R", "A",&
         "S", "T", "E", "R", " ", " ", " ", " ", "S", "P", "A", "C", "E", "-", "T", "I", "M", "E",&
         "A", "T", "T", "R", "I", "B", "U", "T", "E", " ", "M", "E", "S", "S", "A", "G", "E", " ",&
         " ", " ", " ", " ", " ", " ", " ", " ", " ", " ", " ", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, prmsae, wadgtl, wadqck, wattus, watwds, wdschk, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i10 = 10
   latind = 0

   !  check dataset existence, get total number of attribute groups
   dstyp = 8
   CALL wdschk(Wdmsfl, Dsn, dstyp, i, grcnt, retcod)

   IF (retcod == 0) THEN
      !     ok to export, write beginning data header
      WRITE(Sucifl, 99001) Dsn

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT("  DATA   DSN ", i5)
      atind = 0
      atcnt = 0
      Loop_1_1: DO
         !        loop through cluster until exported all questions
         CALL zipi(i10, i0, atuse)
         latind = latind + 1
         !        check attribute existence
         CALL wadqck(Wdmsfl, Dsn, latind, atind)
         IF (atind > 0) THEN
            !           group exists, export it
            atcnt = atcnt + 1
            !           get all of label info
            CALL wadgtl(Wdmsfl, Dsn, atind, atnam, dptr, attyp, atlen, atuswd, atupd)
            WRITE(Sucifl, 99003) atnam, atind
            99003 FORMAT("#ATTRIBUTE ", 6A1, "   INDEX ", i5)
            IF (attyp == 1) THEN
               WRITE(Sucifl, 99004)
               99004 FORMAT("$TYPE  INTEGER")
            ELSE IF (attyp == 2) THEN
               WRITE(Sucifl, 99005)
               99005 FORMAT("$TYPE  REAL")
            ELSE IF (attyp == 3) THEN
               WRITE(Sucifl, 99006)
               99006 FORMAT("$TYPE  CHARACTER")
            ELSE IF (attyp == 4) THEN
               WRITE(Sucifl, 99007)
               99007 FORMAT("$TYPE  DOUBLE PRECISION")
            END IF
            WRITE(Sucifl, 99008) atlen
            99008 FORMAT("$LENGTH ", i4)
            IF (atuswd > 0) THEN
               !              determine required and optional dataset usage
               CALL wattus(atuswd, atuse)
               !              first do required datasets
               obuff = "$REQUIRED"
               ipos = 9
               DO i = 1, 10
                  IF (atuse(i) == 2) THEN
                     ilen = lenstr(i10, cdstyp(1, i))
                     ipos = ipos + 2
                     CALL chrchr(ilen, cdstyp(1, i), obuf1(ipos))
                     ipos = ipos + ilen
                     obuf1(ipos) = ","
                  END IF
               END DO
               IF (ipos > 9) THEN
                  !                 this attribute required for some datasets
                  obuf1(ipos) = " "
                  WRITE(Sucifl, 99009)(obuf1(i), i = 1, ipos - 1)
               END IF
               !              now do optional datasets
               obuff = "$OPTIONAL"
               ipos = 9
               DO i = 1, 10
                  IF (atuse(i) == 1) THEN
                     ilen = lenstr(i10, cdstyp(1, i))
                     ipos = ipos + 2
                     CALL chrchr(ilen, cdstyp(1, i), obuf1(ipos))
                     ipos = ipos + ilen
                     obuf1(ipos) = ","
                  END IF
               END DO
               IF (ipos > 9) THEN
                  !                 this attribute optional for some datasets
                  obuf1(ipos) = " "
                  WRITE(Sucifl, 99009)(obuf1(i), i = 1, ipos - 1)
               END IF
            END IF
            IF (atupd == 1) WRITE(Sucifl, 99010)
            99010 FORMAT("$UPDATE")
            !           export rest of info from data record
            CALL watwds(dptr, drec, dpos)
            CALL prmsae(Wdmsfl, Sucifl, attyp, drec, dpos)
         END IF
         IF (atcnt >= grcnt) THEN

            !           write end data
            WRITE(Sucifl, 99002)
            99002 FORMAT("  END DATA")
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !     problems with this dataset
      WRITE(99, 99011) Dsn
      99011 FORMAT("Unable to export dataset ", i4)
   END IF
   99009 FORMAT(110A1)

END SUBROUTINE prwmae


SUBROUTINE prmsae(Wdmsfl, Sucifl, Attyp, Drec, Dpos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  export attribute type question

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Attyp
   INTEGER, INTENT(IN) :: Drec
   INTEGER, INTENT(IN) :: Dpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for export file
   !  ATTYP  - attribute type
   !  DREC   - record on WDM file
   !  DPOS   - position on record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(5), SAVE :: cdesc

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, i, id, ilen, tlen
   INTEGER, DIMENSION(2) :: ival
   REAL, DIMENSION(2) :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rval, ival)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cdesc/"$", "D", "E", "S", "C"/

   !  + + + EXTERNALS + + +
   EXTERNAL prmsta, watwds, wdnxdv, wdprps, wmsgto

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  back up one data value, then get the next one to get first value
   CALL wdprps(Wdmsfl, Drec, Dpos, i)
   CALL wdnxdv(Wdmsfl, Drec, Dpos, bcword)
   CALL watwds(bcword, id, tlen)

   !  loop to export blocks
   100 IF (id >= 3 .AND. id <= 7) THEN
      !     valid info id
      id = id - 2

      SELECT CASE (id)
      CASE (1)
      CASE (2)

         !        valid attribute responses
         WRITE(Sucifl, 99006)
         99006 FORMAT("$VALID")
         CALL wmsgto(Wdmsfl, Sucifl, tlen, Drec, Dpos)
         GOTO 200
      CASE (3)

         !        default value for attribute, get data value
         CALL wdnxdv(Wdmsfl, Drec, Dpos, ival(1))
         IF (Attyp == 1) THEN
            !           integer format
            WRITE(Sucifl, 99003) ival(1)
            99003 FORMAT("$DEFAULT ", i10)
         ELSE
            !           real format
            WRITE(Sucifl, 99004) rval(1)
            99004 FORMAT("$DEFAULT ", f10.3)
         END IF
         GOTO 200
      CASE (4)

         !        description of attribute
         ilen = 5
         CALL prmsta(Wdmsfl, Sucifl, ilen, cdesc, tlen, Drec, Dpos)
         GOTO 200
      CASE (5)

         !        help for attribute
         WRITE(Sucifl, 99005)
         99005 FORMAT("$HELP")
         CALL wmsgto(Wdmsfl, Sucifl, tlen, Drec, Dpos)
         GOTO 200
      END SELECT

      !     attribute range
      DO i = 1, 2
         !        read min and max
         CALL wdnxdv(Wdmsfl, Drec, Dpos, ival(i))
      END DO
      IF (Attyp == 1) THEN
         !        integer format
         WRITE(Sucifl, 99001) ival

         !        + + + OUTPUT FORMATS + + +
         99001 FORMAT("$RANGE ", i10, " : ", i10)
      ELSE
         !        real format
         WRITE(Sucifl, 99002) rval
         99002 FORMAT("$RANGE ", f10.3, " : ", f10.3)
      END IF

   END IF

   !  get next block control word
   200 CALL wdnxdv(Wdmsfl, Drec, Dpos, bcword)
   IF (bcword > 0) THEN
      !     more info to come, split block control word
      CALL watwds(bcword, id, tlen)
   ELSE
      id = 0
   END IF
   IF (id > 0) GOTO 100

END SUBROUTINE prmsae
