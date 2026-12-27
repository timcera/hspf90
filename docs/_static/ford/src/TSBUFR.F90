!

SUBROUTINE tsbtim(Tunit, Tstep, Dtrans, Qualfg)
   USE hspf_timeseries_buffer_state, ONLY: ctu, &
         cts, &
         ctrans, &
         cqual
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the current time units, time step, data transformation,
   !  and data quality flag for the time-series data in use.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Dtrans
   INTEGER, INTENT(IN) :: Qualfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TUNIT  - time units of data,
   !  1 - seconds          4 - days
   !  2 - minutes          5 - months
   !  3 - hours            6 - years
   !  TSTEP  - time step of data
   !  DTRANS - data transformation code,
   !  0 - ave,same
   !  1 - sum,div
   !  2 - max
   !  3 - min
   !  QUALFG - allowed quality code

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CTu = Tunit
   CTs = Tstep
   CTrans = Dtrans
   CQual = Qualfg

END SUBROUTINE tsbtim


SUBROUTINE tsbwds(Wdmsfl, Dsn)
   USE hspf_timeseries_buffer_state, ONLY: cfilun, &
         cdsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the current WDM file unit number and data-set number
   !  for the time-series data in use.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file containing data
   !  DSN    - data-set number on WDM file

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ldsn, lwdmfl

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  adjust wdm and dsn as needed
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)

   CFilun = lwdmfl
   CDsn = ldsn

END SUBROUTINE tsbwds


SUBROUTINE tsbget(Sdate, Nval, Rval, Retcod)
   USE hspf_timeseries_buffer_state, ONLY: &
         mxid, &
         buflen, &
         cfilun, &
         cdsn, &
         ctu, &
         cts, &
         ctrans, &
         cqual, &
         bfilun, &
         bdsn, &
         btu, &
         bts, &
         btrans, &
         bqual, &
         bsdate, &
         bnval, &
         bsrec, &
         bnrec, &
         bdatid, &
         numid, &
         frerec, &
         tsbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Retrieve the time-series data specified by the current
   !  time-series specifications (in ctsbuf.inc).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, DIMENSION(6), INTENT(IN) :: Sdate
   INTEGER, INTENT(IN) :: Nval
   REAL, DIMENSION(Nval), INTENT(OUT) :: Rval
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SDATE  - starting date of data being retrieved
   !  NVAL   - number of values to retrieve
   !  RVAL   - buffer of time-series data retrieved
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -8 - invalid date
   !  -14 - date specified not within valid range for data set
   !  -20 - problem with one or more of following:
   !  GPFLG, DXX, NVAL, QUALVL, LTSTEP, LTUNIT
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bpos, cdatid, copyfg, datfg, delcnt, endrec, eoff, gnval, gperec, i, i1, i6, insptr, &
         ipos, irec, j, lnval, maxgrp, mid, opos, recpgr, soff, tgroup
   INTEGER, DIMENSION(6) :: cedate, gredat, grsdat, ledat, lsdat, lstart, tbsdat
   REAL :: nodat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, copyi, copyr, timadd, timcvt, timdif, tsbini, wdbase, wdtget, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i6 = 6
   nodat = -1.0E10

   !  may need to initialize time-series buffer stuff
   CALL tsbini

   !  make copy of start date and be sure its midnight convention of 00:00
   CALL copyi(i6, Sdate, lstart)
   CALL timcvt(lstart)
   !  determine ending date for data requested
   CALL timadd(lstart, CTu, CTs, Nval, cedate)
   !  get base/group dates and other info for data
   CALL wdbase(CFilun, CDsn, lstart, tbsdat, tgroup, grsdat, gredat, maxgrp, Retcod)
   IF (Retcod == 0) THEN
      !     convert to midnight convention of 00:00
      CALL timcvt(grsdat)
      CALL timcvt(gredat)
      IF (tgroup == 6) THEN
         !        use leap year to assure max number of values in group
         grsdat(1) = 1992
         gredat(1) = 1993
      ELSE IF (tgroup == 5) THEN
         !        use January to assure max number of values in group
         grsdat(2) = 1
         gredat(1) = grsdat(1)
         gredat(2) = 2
      END IF
      !     determine max number of values in group
      CALL timdif(grsdat, gredat, CTu, CTs, gnval)
      IF (gnval < BUFLEN) THEN
         !        may fit more than 1 group on each record
         gperec = BUFLEN / gnval
         recpgr = 1
      ELSE
         !        how may records needed for each group
         recpgr = gnval / BUFLEN + 1
         gperec = 1
      END IF
      !         don't exceed max number of groups allowable for data set
      IF (gperec >= maxgrp) gperec = maxgrp - 1

      IF (recpgr < MXID) THEN
         !        use time-series buffer for data retrieval
         opos = 1
         datfg = 0
         !        start looping through data groups at base date
         CALL copyi(i6, tbsdat, grsdat)
         Loop_1_2: DO
            !           loop through groups of data
            CALL timadd(grsdat, tgroup, i1, gperec, gredat)
            IF (datfg == 0) THEN
               !              see if data group surrounds requested start date
               CALL ckdate(gredat, lstart, datfg)
               !               end of group preceeds requested start date, set flag to skip
               IF (datfg < 0) datfg = 0
            ELSE
               !              passed start date, is group after end date?
               CALL ckdate(cedate, grsdat, datfg)
               !               group starts at requested end date, exit data get loop
               IF (datfg == 0) datfg = -1
            END IF

            IF (datfg == 1) THEN
               !              this group needed for requested data, set current id
               IF (tgroup < 6) THEN
                  !                 need to include more than just year
                  cdatid = 0
                  DO i = 1, 7 - tgroup
                     j = 7 - tgroup - i
                     cdatid = cdatid + grsdat(i) * 100**j
                  END DO
               ELSE
                  !                 only group starting year needed
                  cdatid = grsdat(1)
               END IF
               mid = 0
               IF (NUmid > 0) THEN
                  !                 data previously stored in buffer, look for match of current
                  i = 0
                  Loop_2_1: DO
                     !                    look through specs of previous data
                     i = i + 1
                     IF (BFilun(i) == CFilun .AND. BDsn(i) == CDsn .AND. BTu(i) == CTu .AND. BTs(i)&
                           == CTs .AND. BDatid(i) == cdatid .AND. BTrans(i) == CTrans) mid = i
                     IF (i >= NUmid .OR. mid/=0) EXIT Loop_2_1
                  END DO Loop_2_1
               END IF

               !TMP           if (mid.ne.0) write (*,*) 'match found for data at pos',MID
               IF (mid == 0) THEN
                  !                 needed data not found in buffer
                  endrec = FRerec + recpgr - 1
                  IF (endrec > MXID) THEN
                     !                    at end of buffer records, go back to 1st record
                     !TMP                 write (*,*) 'crossing max buffer boundary'
                     !TMP                 write (99,*) 'crossing max buffer boundary'
                     FRerec = 1
                     endrec = recpgr
                  END IF

                  delcnt = 0
                  insptr = 0
                  IF (NUmid > 0) THEN
                     !                    clear out any IDs using needed buffer records
                     DO i = 1, NUmid
                        !                       check each ID
                        IF (BSrec(i) >= FRerec .AND. BSrec(i) <= endrec) THEN
                           !                          this IDs records conflict with needed records,
                           ! remove 'em
                           delcnt = delcnt + 1
                           !                       always insert at 1st ID being deleted
                           IF (insptr == 0) insptr = i
                        ELSE IF (insptr == 0 .AND. i < NUmid) THEN
                           !                          see if data is to be inserted here (when not
                           ! deleting)
                           !                       insert data at this position in ID arrays
                           IF (FRerec >= BSrec(i) + BNrec(i) .AND. FRerec <= BSrec(i + 1)) insptr &
                                 = i + &
                                 1
                        END IF
                     END DO
                  END IF

                  !                 not inserting, must be adding to end
                  IF (insptr == 0) insptr = NUmid + 1

                  IF (delcnt > 0) THEN
                     !                    need to remove some existing data IDs
                     !TMP                 write (*,*) 'remove',DELCNT,' data IDs, starting
                     !at',INSPTR
                     NUmid = NUmid - delcnt
                     DO i = insptr, NUmid
                        !                       adjust positions in arrays
                        !TMP                    write (*,*) 'removing data ID at position',I
                        BFilun(i) = BFilun(i + delcnt)
                        BDsn(i) = BDsn(i + delcnt)
                        BTu(i) = BTu(i + delcnt)
                        BTs(i) = BTs(i + delcnt)
                        BTrans(i) = BTrans(i + delcnt)
                        CALL copyi(i6, BSdate(1, i + delcnt), BSdate(1, i))
                        BNval(i) = BNval(i + delcnt)
                        BQual(i) = BQual(i + delcnt)
                        BSrec(i) = BSrec(i + delcnt)
                        BNrec(i) = BNrec(i + delcnt)
                        BDatid(i) = BDatid(i + delcnt)
                     END DO
                  END IF

                  NUmid = NUmid + 1
                  !TMP              write (*,*) 'inserting ID at position',INSPTR,' of',NUMID
                  IF (insptr < NUmid) THEN
                     !                    need to adjust arrays to insert data ID
                     !TMP                 if (delcnt.eq.0) write (*,*)
                     !TMP                 $         'insert ID into empty space at position',INSPTR
                     DO i = NUmid, insptr + 1, -1
                        !                       adjust positions in arrays
                        BFilun(i) = BFilun(i - 1)
                        BDsn(i) = BDsn(i - 1)
                        BTu(i) = BTu(i - 1)
                        BTs(i) = BTs(i - 1)
                        BTrans(i) = BTrans(i - 1)
                        CALL copyi(i6, BSdate(1, i - 1), BSdate(1, i))
                        BNval(i) = BNval(i - 1)
                        BQual(i) = BQual(i - 1)
                        BSrec(i) = BSrec(i - 1)
                        BNrec(i) = BNrec(i - 1)
                        BDatid(i) = BDatid(i - 1)
                     END DO
                  END IF
                  BFilun(insptr) = CFilun
                  BDsn(insptr) = CDsn
                  BTu(insptr) = CTu
                  BTs(insptr) = CTs
                  BTrans(insptr) = CTrans
                  CALL copyi(i6, grsdat, BSdate(1, insptr))
                  CALL timdif(grsdat, gredat, CTu, CTs, BNval(insptr))
                  BQual(insptr) = CQual
                  BSrec(insptr) = FRerec
                  BNrec(insptr) = recpgr
                  BDatid(insptr) = cdatid
                  !                 init buffer records to indicate no data retrieved
                  i = recpgr * BUFLEN
                  CALL zipr(i, nodat, TSbuf(1, FRerec))
                  mid = insptr
                  FRerec = FRerec + BNrec(insptr)
               END IF

               !              put requested data from this group into output data array
               CALL copyi(i6, grsdat, lsdat)
               bpos = 1
               irec = BSrec(mid)
               copyfg = 0
               DO i = 1, gperec
                  !                 loop through data groups in this buffer ID
                  CALL timadd(lsdat, tgroup, i1, i1, ledat)
                  IF (copyfg == 0) THEN
                     !                    see if data group surrounds requested start date
                     CALL ckdate(ledat, lstart, copyfg)
                     !                   end of group preceeds requested start date, set flag to
                     ! skip
                     IF (copyfg < 0) copyfg = 0
                  ELSE
                     !                    passed start date, is group after end date?
                     CALL ckdate(cedate, lsdat, copyfg)
                     !                   group starts at requested end date, no copy
                     IF (copyfg == 0) copyfg = -1
                  END IF

                  !                 how many values in this data group
                  CALL timdif(lsdat, ledat, CTu, CTs, gnval)
                  IF (copyfg == 1) THEN
                     !                    has this data group actually been retrieved
                     !                   1st data value of group is unitialized, get data group
                     !TMP           write (*,*) 'WDTGETing',GNVAL,' values from DSN',CDSN
                     IF (abs(TSbuf(bpos, irec) - nodat) < 1.0E-10) THEN
                        CALL wdtget(CFilun, CDsn, CTs, lsdat, gnval, CTrans, CQual, CTu, &
                              TSbuf(bpos, irec), Retcod)
                     END IF
                     !                    need to offset for start date?
                     CALL timdif(lsdat, lstart, CTu, CTs, soff)
                     !                    need to offset for end date?
                     CALL timdif(cedate, ledat, CTu, CTs, eoff)
                     !                    copy data on record to output array
                     lnval = gnval - soff - eoff
                     ipos = bpos + soff
                     IF (ipos > BUFLEN) THEN
                        !                       need to adjust record and offset
                        irec = irec + (ipos / BUFLEN)
                        ipos = mod(ipos, BUFLEN)
                        IF (ipos == 0) THEN
                           !                          position at end of previous record
                           irec = irec - 1
                           ipos = BUFLEN
                        END IF
                     END IF
                     !TMP                 write (*,*) 'putting',LNVAL,' values to output buffer'
                     !TMP                 write (*,*) 'starting at position',SOFF+1,' of buffer
                     !record',I
                     CALL copyr(lnval, TSbuf(ipos, irec), Rval(opos))
                     opos = opos + lnval
                  END IF
                  !                 increment to start of next data group
                  CALL copyi(i6, ledat, lsdat)
                  !                 increment position on buffer record
                  bpos = bpos + gnval
               END DO
            END IF

            !           increment to start of next data group
            CALL copyi(i6, gredat, grsdat)
            IF (datfg < 0 .OR. Retcod/=0) EXIT Loop_1_2
         END DO Loop_1_2
      ELSE
         !        too much data to fit in time-series buffer, use generic get
         CALL wdtget(CFilun, CDsn, CTs, lstart, Nval, CTrans, CQual, CTu, Rval, Retcod)
      END IF
   END IF

END SUBROUTINE tsbget


SUBROUTINE wdbase(Wdmsfl, Dsn, Sdate, Tbsdat, Tgroup, Grsdat, Gredat, Maxgrp, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get base date, start/end dates of group, time units,
   !  time step, and variable time flag for WDM data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, DIMENSION(6), INTENT(IN) :: Sdate
   INTEGER, DIMENSION(6), INTENT(OUT) :: Tbsdat
   INTEGER, INTENT(OUT) :: Tgroup
   INTEGER, DIMENSION(6), INTENT(OUT) :: Grsdat
   INTEGER, DIMENSION(6), INTENT(OUT) :: Gredat
   INTEGER, INTENT(OUT) :: Maxgrp
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data set number on WDM file
   !  SDATE  - starting date of data
   !  TBSDAT - base starting date
   !  TGROUP - data group pointer
   !  GRSDAT - starting date of data group
   !  GREDAT - ending date of data group
   !  MAXGRP - max number of data groups allowed for data set
   !  RETCOD - return code,
   !  -14 - requested start date preceeds base start date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: frec, i, i1, ipos, pdat, pdatv, saind
   INTEGER, DIMENSION(1) :: saval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdgivl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdbsgi, wddsck, wtegrp, wtsgrp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   CALL wddsck(Wdmsfl, Dsn, frec, Retcod)
   IF (Retcod == 0) THEN
      !     get pointer to first group pointer
      ipos = 11
      pdat = wdgivl(Wdmsfl, frec, ipos)
      !     get max number of group pointers
      ipos = 12
      pdatv = wdgivl(Wdmsfl, frec, ipos)
      !     determine max number of data groups on data set
      Maxgrp = pdatv - pdat - 2

      !     set default base date
      Tbsdat(1) = -999
      Tbsdat(2) = 1
      Tbsdat(3) = 1
      Tbsdat(4) = 0
      Tbsdat(5) = 0
      Tbsdat(6) = 0
      !     get base date pointers
      DO i = 1, 4
         saind = i + 26
         CALL wdbsgi(Wdmsfl, Dsn, saind, i1, saval, Retcod)
         !           valid attribute value exists
         IF (Retcod == 0) Tbsdat(i) = saval(1)
      END DO

      !     get group pointer for data
      saind = 34
      CALL wdbsgi(Wdmsfl, Dsn, saind, i1, saval, Retcod)
      IF (Retcod == 0) THEN
         !        group pointer found
         Tgroup = saval(1)
      ELSE
         !        group pointer not found, set to default
         Tgroup = 6
         !        reset return code
         Retcod = 0
      END IF

      !     determine start of data group
      CALL wtsgrp(Sdate, Tgroup, Grsdat)
      !     determine end of 1st data group
      CALL wtegrp(Sdate, Tgroup, Gredat)

      !         base year after start of data group requested
      IF (timchk(Tbsdat, Grsdat) == -1) Retcod = -14
   END IF

END SUBROUTINE wdbase


SUBROUTINE tsbclr(Wdmsfl, Dsn)
   USE hspf_timeseries_buffer_state, ONLY: &
         bfilun, &
         bdsn, &
         btu, &
         bts, &
         btrans, &
         bqual, &
         bsdate, &
         bnval, &
         bsrec, &
         bnrec, &
         bdatid, &
         numid
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Remove data from the time-series buffer which may have been
   !  modified in the WDM file, but not in the buffer.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - data-set number on WDM file

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i0, i6, id

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i6 = 6

   IF (NUmid > 0) THEN
      !     data stored in buffer
      DO id = 1, NUmid
         !        see if input data set matches any data in buffer
         IF (BFilun(id) == Wdmsfl .AND. BDsn(id) == Dsn) THEN
            !           WDM file and data set match, remove them
            IF (id < NUmid) THEN
               !              shift stored data information in buffer
               DO i = id, NUmid - 1
                  !                 move all info stored after this ID
                  BFilun(i) = BFilun(i + 1)
                  BDsn(i) = BDsn(i + 1)
                  BTu(i) = BTu(i + 1)
                  BTs(i) = BTs(i + 1)
                  BTrans(i) = BTrans(i + 1)
                  CALL copyi(i6, BSdate(1, i + 1), BSdate(1, i))
                  BNval(i) = BNval(i + 1)
                  BQual(i) = BQual(i + 1)
                  BSrec(i) = BSrec(i + 1)
                  BNrec(i) = BNrec(i + 1)
                  BDatid(i) = BDatid(i + 1)
               END DO
            END IF
            !           zero out last ID of information
            BFilun(NUmid) = 0
            BDsn(NUmid) = 0
            BTu(NUmid) = 0
            BTs(NUmid) = 0
            BTrans(NUmid) = 0
            CALL zipi(i6, i0, BSdate(1, NUmid))
            BNval(NUmid) = 0
            BQual(NUmid) = 0
            BSrec(NUmid) = 0
            BNrec(NUmid) = 0
            BDatid(NUmid) = 0
            NUmid = NUmid - 1
         END IF
      END DO
   END IF

END SUBROUTINE tsbclr


SUBROUTINE tsbini
   USE hspf_timeseries_buffer_state, ONLY: &
         mxid, &
         buflen, &
         bfilun, &
         bdsn, &
         btu, &
         bts, &
         btrans, &
         bqual, &
         bsdate, &
         bnval, &
         bsrec, &
         bnrec, &
         bdatid, &
         numid, &
         frerec, &
         tsbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize time-series buffer common variables.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +
   INTEGER, SAVE :: initfg

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i0
   REAL :: r0

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA initfg/0/

   !  + + + EXTERNALS + + +
   EXTERNAL zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   r0 = 0.0

   IF (initfg == 0) THEN
      !     init data buffer specification parameters
      CALL zipi(MXID, i0, BFilun)
      CALL zipi(MXID, i0, BDsn)
      CALL zipi(MXID, i0, BTu)
      CALL zipi(MXID, i0, BTs)
      CALL zipi(MXID, i0, BTrans)
      CALL zipi(MXID, i0, BQual)
      CALL zipi(6 * MXID, i0, BSdate)
      CALL zipi(MXID, i0, BNval)
      CALL zipi(MXID, i0, BSrec)
      CALL zipi(MXID, i0, BNrec)
      CALL zipi(MXID, i0, BDatid)
      !     init counter and free data buffer position
      NUmid = 0
      FRerec = 1
      !     init actual data buffer
      CALL zipr(BUFLEN * MXID, r0, TSbuf)
      !     indicate intialization has been performed
      initfg = 1
   END IF

END SUBROUTINE tsbini
