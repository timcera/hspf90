!

SUBROUTINE wtfndt(Wdmsfl, Dsn, Gpflg, Tdsfrc, Sdat, Edat, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determine starting and ending dates of data in data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Gpflg
   INTEGER, INTENT(OUT) :: Tdsfrc
   INTEGER, DIMENSION(6), INTENT(OUT) :: Sdat
   INTEGER, DIMENSION(6), INTENT(OUT) :: Edat
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  GPFLG  - get(1)/put(2) flag
   !  TDSFRC - data-set first record number
   !  SDAT   - starting date of data in dsn
   !  EDAT   - ending date of data in dsn
   !  RETCOD - return code
   !  0 - everything is O.K.
   !  -6 - no data present
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: curbks, curcmp, curpos, curqua, currec, curtst, curtun, dstyp, grcnt, grepos, &
         & grpend, grpind, grpstr, grspos, i, ldsn, lwdmfl, msflg, pdat, pdatv, rind, tgrnum, &
         & tgroup, tgrpst, tsptad, tstep
   INTEGER(KIND=INT32) :: curnov, greptr, grsptr, i4nval, i4zro, numskp
   INTEGER, DIMENSION(6) :: ndat, tbsdat, tdat, xdat
   REAL :: tolr, tsfill

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timcnv, wbcwsp, wdatcp, wdptsp, wdscha, wdskbk, wid2ud, wtdspm, wtegrp, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4zro = 0
   tstep = 1
   Retcod = 0
   i = 6
   CALL zipi(i, Retcod, Sdat)
   CALL zipi(i, Retcod, Edat)

   !  adjust wdm and dsn as needed
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)

   dstyp = 1
   CALL wdscha(lwdmfl, ldsn, dstyp, Gpflg, Tdsfrc, grcnt, Retcod)
   IF (Tdsfrc == 0) THEN
      WRITE(*, *) "WDM:WDTMS2:WTFNDT:", lwdmfl, ldsn, dstyp, Gpflg, Tdsfrc
      Retcod = -6
   END IF

   IF (Retcod == 0) THEN
      !     bring label into buffer
      rind = wdrcgo(lwdmfl, Tdsfrc)
      CALL wtdspm(lwdmfl, WIbuff(1, rind), WRbuff(1, rind), tsfill, tgroup, tolr, tbsdat, tsptad)

      !     calculate pointer to first group pointer
      pdat = WIbuff(11, rind)
      tgrpst = pdat + 2

      !     calculate max number of group pointers
      pdatv = WIbuff(12, rind)
      tgrnum = pdatv - pdat - 2

      !     look for first group with data
      grpstr = 0
      grpind = 0
      grpend = 0
      grspos = tgrpst - 1
      Loop_1_3: DO

         grpind = grpind + 1
         grspos = grspos + 1
         IF (WIbuff(grspos, rind)/=i4zro) THEN
            grpstr = grpind
            grsptr = WIbuff(grspos, rind)
         END IF
         IF (grpstr/=0 .OR. grspos >= pdatv - 1) THEN

            IF (grpstr > 0) THEN
               !              look for last group with data
               grepos = pdatv - 1
               grpind = tgrnum + 1
               Loop_2_2: DO

                  grpind = grpind - 1
                  IF (WIbuff(grepos, rind)/=i4zro) THEN
                     grpend = grpind
                     greptr = WIbuff(grepos, rind)
                  ELSE
                     grepos = grepos - 1
                  END IF
                  IF (grpend/=0) THEN

                     !                    calc exact starting date for date
                     i4nval = grpstr - 1
                     !                    find start date of beginning of group
                     CALL timadd(tbsdat, tgroup, tstep, i4nval, Sdat)
                     !                    get starting record for data
                     CALL wdptsp(grsptr, currec, curpos)
                     rind = wdrcgo(lwdmfl, currec)

                     curbks = curpos
                     numskp = 1
                     DO
                        !                       loop to look for defined data
                        !                       skip to next block control word
                        CALL wdskbk(lwdmfl, numskp, currec, curbks)
                        !                       be sure record is in buffer
                        rind = wdrcgo(lwdmfl, currec)
                        !                       split up block control word
                        CALL wbcwsp(WIbuff(curbks, rind), curnov, curtst, curtun, curcmp, curqua)
                        IF (curqua == 31) THEN
                           !                          skip this block
                           CALL timadd(Sdat, curtun, curtst, curnov, tdat)
                           CALL wdatcp(tdat, Sdat)
                        END IF
                        numskp = 2
                        IF (curcmp == 0) numskp = curnov + 1
                        IF (curqua/=31) THEN

                           !                          calc exact ending date for data
                           msflg = 0
                           !                          find start date of beginning of group
                           i4nval = grpend - 1
                           IF (grpend/=grpstr) THEN
                              !                             ending record is not starting record
                              CALL timadd(tbsdat, tgroup, tstep, i4nval, xdat)
                              !                             get starting record for last group with
                              ! data
                              CALL wdptsp(greptr, currec, curpos)
                              rind = wdrcgo(lwdmfl, currec)
                              curbks = curpos
                              numskp = 1
                           ELSE
                              !                             we are looking in the starting group,
                              ! from current date
                              CALL timadd(Sdat, curtun, curtst, curnov, xdat)
                              !                             are we at the end of the starting group
                              ! and data?
                              CALL wtegrp(Sdat, tgroup, ndat)
                              IF (timchk(ndat, xdat) == 0) msflg = -1
                           END IF
                           IF (msflg == 0) THEN
                              !                             find start of next group
                              CALL wtegrp(xdat, tgroup, ndat)
                              Loop_4_1: DO

                                 !                                loop to look for end of defined
                                 ! data
                                 !                                skip to next block control word
                                 CALL wdskbk(lwdmfl, numskp, currec, curbks)
                                 !                                be sure record is in buffer
                                 rind = wdrcgo(lwdmfl, currec)
                                 !                                split up block control word
                                 CALL wbcwsp(WIbuff(curbks, rind), curnov, curtst, curtun, curcmp, &
                                       & curqua)
                                 IF (curqua/=31) THEN
                                    !                                   data not missing
                                    msflg = 0
                                 ELSE IF (msflg == 0) THEN
                                    !                                   begin missing data, save
                                    ! start of this block
                                    CALL wdatcp(xdat, Edat)
                                    msflg = 1
                                 END IF
                                 !                                skip this block
                                 CALL timadd(xdat, curtun, curtst, curnov, tdat)
                                 CALL wdatcp(tdat, xdat)
                                 numskp = 2
                                 IF (curcmp == 0) numskp = curnov + 1
                                 IF (timchk(xdat, ndat)/=1 .OR. curnov <= i4zro) EXIT Loop_4_1
                              END DO Loop_4_1
                           END IF

                           IF (msflg <= 0) CALL wdatcp(xdat, Edat)
                           !                          convert ending date to old format
                           CALL timcnv(Edat)
                           EXIT Loop_2_2
                        END IF
                     END DO
                  END IF
               END DO Loop_2_2
            ELSE
               !              no data present
               Retcod = -6
            END IF
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3
   END IF

END SUBROUTINE wtfndt


SUBROUTINE wtdscu(Swdsfl, Sdsn, Twdsfl, Tdsn, Uptfl, Gsdat, Gedat, Nrval, Rval, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  copy from a data set to another any timeseries data between
   !  start and end dates

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Swdsfl
   INTEGER, INTENT(IN) :: Sdsn
   INTEGER, INTENT(IN) :: Twdsfl
   INTEGER, INTENT(IN) :: Tdsn
   INTEGER, INTENT(IN) :: Uptfl
   INTEGER, DIMENSION(6), INTENT(IN) :: Gsdat
   INTEGER, DIMENSION(6), INTENT(IN) :: Gedat
   INTEGER, INTENT(IN) :: Nrval
   REAL, DIMENSION(Nrval), INTENT(OUT) :: Rval
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SWDSFL - source watershed data management file unit number
   !  SDSN   - source data-set number
   !  TWDSFL - target watershed data management file unit number
   !  TDSN   - target data-set number
   !  UPTFL  - update file unit number
   !  GSDAT  - copy start date array
   !  GEDAT  - copy end date array
   !  NRVAL  - intermediate storage buffer size (recommended size 1000)
   !  RVAL   - intermediate storage buffer
   !  RETCOD - return code
   !  0 - everything is O.K.
   !  -9 - data not present in current group
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -14 - date specified not within valid range for data set
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range
   !  -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addafg, alterd, badjfg, carflg, chk, compfg, cqua, ctst, ctun, donfg, gpflg, ltstep, &
         & ltunit, luptfl, oqua, otst, otun, rcnt, remtst, remtun, rind, sbks, scmp, sdsfrc, &
         & sgpind, sgpsen, sngrp, spos, squa, srec, stgrp, stspt, stst, stun, tbks, tcmp, &
         & tcode, tdsfrc, tgpind, tgpsen, timflg, tlstgp, tngrp, tpos, tqua, trec, tsform, &
         & tsptad, tsstep, ttgrp, ttspt, ttst, ttun, upflg, uqua, utst, utun, vbtime
   INTEGER, DIMENSION(6) :: cgpedt, csdat, curdat, scdat, sgpedt, sgpsdt, tcdat, tgpedt, tgpsdt, &
         & ucedat, ucsdat, xdat
   REAL :: cval, remval, stolr, stsfil, sval, tprval, ttolr, ttsfil, tval, uval, xval
   INTEGER(KIND=INT32) :: dpos, i4one, nval, scnt, snov, tcnt, tgcnt, tnov

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdfx, timdif, tsbclr, wdatcp, wdmodt, wtdspx, wtegrp, wtfndg, wtgpck, &
         & wtgtnv, wtptvl, wtskvl

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   luptfl = Uptfl
   Retcod = 0
   alterd = 0
   badjfg = 0
   i4one = 1
   donfg = 0
   sngrp = 1
   tngrp = 1
   tlstgp = 0
   carflg = 0
   IF (luptfl == 0) THEN
      !     no update file
      upflg = 0
   ELSE
      upflg = 1
      !     be sure we are at start of update file
      REWIND luptfl
   END IF
   CALL wdatcp(Gsdat, csdat)

   !  get units and timestep for copy
   CALL timdfx(csdat, Gedat, nval, ltunit, ltstep)

   !  get info about source data set
   gpflg = 1
   CALL wtfndg(Swdsfl, Sdsn, gpflg, csdat, ltstep, ltunit, nval, sdsfrc, stsfil, stgrp, stolr, &
         & stspt, sgpind, sgpsen, sgpsdt, xdat, Retcod)

   !  get info about target data set
   gpflg = 2
   CALL wtfndg(Twdsfl, Tdsn, gpflg, csdat, ltstep, ltunit, nval, tdsfrc, ttsfil, ttgrp, ttolr, &
         & ttspt, tgpind, tgpsen, tgpsdt, xdat, Retcod)

   IF (Retcod == 0) THEN
      !     get other info about target dsn
      rind = wdrcgo(Twdsfl, tdsfrc)
      CALL wtdspx(WIbuff(1, rind), compfg, tsform, vbtime, tsstep, tcode)
      CALL wdatcp(csdat, curdat)

      !         adjust local time units to match requirments of target dataset
      IF (vbtime == 1) ltunit = tcode

      !     group loop
      50 IF (sngrp > 0) THEN
         IF (sngrp == 2) sgpind = sgpind + 1
         !        find out end of group
         CALL wtegrp(sgpsdt, stgrp, sgpedt)
         !             this is last group
         IF (sgpind == sgpsen) CALL wdatcp(Gedat, sgpedt)
         !        skip values in source dsn, dont need source VBTIME since
         addafg = 0
         CALL wtskvl(Swdsfl, sgpind, sgpsdt, csdat, sdsfrc, stsfil, stgrp, badjfg, addafg, addafg, &
               & srec, sbks, spos, snov, sval, xval, stst, stun, scmp, squa, scnt, scdat, &
               & Retcod)
         sngrp = 0
      END IF
      IF (tngrp/=0) THEN
         IF (tngrp == 2) tgpind = tgpind + 1
         !        find out end of group
         CALL wtegrp(tgpsdt, ttgrp, tgpedt)
         IF (tgpind == tgpsen) THEN
            !           this is last group
            tlstgp = 1
            !JK         6/94      dont go too far
            CALL wdatcp(Gedat, cgpedt)
         ELSE
            !           ck group at end on target group
            CALL wdatcp(tgpedt, cgpedt)
         END IF
         tngrp = 0
      END IF
      !     skip values in target dsn
      CALL wtgpck(Twdsfl, tgpind, tgpsdt, csdat, ltunit, tdsfrc, ttsfil, ttgrp, vbtime, trec, &
            & tbks, tpos, tnov, tval, tprval, ttst, ttun, tcmp, tqua, tcnt, tcdat, Retcod)

      rcnt = 0
      IF (carflg == 1) THEN
         !        fill in saved value
         rcnt = rcnt + 1
         Rval(rcnt) = cval
         CALL timadd(curdat, ctun, ctst, i4one, xdat)
         CALL wdatcp(xdat, curdat)
         carflg = 0
      END IF

      !     loop to fill buffer of similar values for put
      100 IF (Retcod == 0 .AND. upflg/=0) THEN
         DO
            !           get current update file info
            READ(luptfl, 99001, END=120) ucsdat, utst, utun, uval, uqua

            !           + + + INPUT FORMATS + + +
            99001 FORMAT(i6, 5I3, i6, i7, f11.0, i7)
            CALL timadd(ucsdat, utun, utst, i4one, ucedat)
            !           check to see if update ends after current date
            IF (timchk(ucedat, curdat)/=1) GOTO 140
         END DO
         !        end of update file, dont try to read more
         120 luptfl = 0
         140 upflg = 0
      END IF

      IF (rcnt > 0) THEN
         !        save old values
         otst = ctst
         otun = ctun
         oqua = cqua
      END IF

      !     now copy some data, which source
      IF (luptfl > 0) THEN
         !        try update file
         timflg = timchk(curdat, ucsdat)
      ELSE
         !        no update file, use source data set
         timflg = 1
      END IF
      !             part of update interval is current
      !             how much, what value, adjust UTUN,UTST,UVAL
      !             ************* NOT YET IMPLEMENTED ************
      IF (timflg < 0) Retcod = -5
      IF (timflg <= 0) THEN
         !        save current update value for target dsn
         cval = uval
         ctst = utst
         ctun = utun
         cqua = uqua
         !        read more data from update file
         upflg = 1
      ELSE
         timflg = timchk(curdat, scdat)
         IF (timflg == 0) THEN
            !           save current source value for target dsn
            cval = sval
            ctst = stst
            ctun = stun
            cqua = squa
         ELSE
            !           only part of source interval is needed
            !           how much, what value, adjust SVAL,STUN,STST
            !           *********** NOT YET IMPLEMENTED ***********
            Retcod = -4
         END IF
      END IF

      IF (rcnt == 0) THEN
         !        first time thru
         chk = 1
         otst = ctst
         otun = ctun
         oqua = cqua
      ELSE IF (otst == ctst .AND. otun == ctun .AND. oqua == cqua) THEN
         !        this value has same characteristics as last one
         chk = 1
      ELSE
         !        set flag to stop filling buffer
         chk = 0
      END IF

      IF (chk == 1) THEN
         rcnt = rcnt + 1
         Rval(rcnt) = cval
         CALL timadd(curdat, ctun, ctst, i4one, xdat)
         CALL wdatcp(xdat, curdat)
         !        check for end of buffer
         !               end of buffer
         IF (rcnt == Nrval) chk = -2
         !        check for end of group
         IF (timchk(curdat, cgpedt) <= 0) THEN
            chk = -1
            tngrp = 2
            !           set beginning of next group (is this needed?)
            CALL wdatcp(tgpedt, tgpsdt)
         END IF
         IF (tlstgp == 1) THEN
            !                 last group done, finished
            IF (timchk(curdat, Gedat) <= 0) donfg = 1
         END IF
      END IF
      Loop_1_1: DO

         !        get next values(S) from source dsn
         scnt = scnt + 1
         IF (scnt > snov) THEN
            !           check for group boundary
            CALL timadd(scdat, stun, stst, i4one, xdat)
            IF (timchk(xdat, sgpedt) == 0) THEN
               !              end of group
               sngrp = 2
               !              set start of new group
               CALL wdatcp(sgpedt, sgpsdt)
            END IF
         END IF
         IF (sngrp == 0) THEN
            CALL wtgtnv(Swdsfl, scnt, snov, scmp, srec, sbks, stst, stun, squa, spos, scdat, sval, &
                  & xdat)
            CALL wdatcp(xdat, scdat)
         END IF
         !        with an updated value, get whole span
         IF (upflg/=1 .OR. timchk(scdat, ucedat)/=1 .OR. sngrp/=0) THEN

            IF (chk == 1 .AND. sngrp == 0) GOTO 100

            IF (Retcod == 0) THEN
               !              fill in target dsn
               dpos = 1
               remtun = 0
               CALL timdif(csdat, tgpedt, otun, otst, tgcnt)
               tsptad = 0
               CALL wtptvl(Twdsfl, rcnt, otun, otst, tdsfrc, ttsfil, ttolr, oqua, Rval, tgcnt, &
                     & tsptad, tgpedt, compfg, trec, tbks, tpos, tnov, tval, tprval, ttst, &
                     & ttun, tcmp, tqua, tcdat, dpos, remtun, remtst, remval)
               IF (dpos < rcnt) WRITE(*, *) "BIG PROBLEM WITH COPY PUT"
               CALL wdatcp(curdat, csdat)
               IF (sngrp == 0 .AND. chk/=-2) carflg = 1
               !              clear modified data from time-series buffer
               CALL tsbclr(Twdsfl, Tdsn)
               alterd = 1
            END IF
            IF (donfg == 0 .AND. Retcod == 0) GOTO 50

            !         set dataset modification date attribute for target dataset
            IF (alterd == 1) CALL wdmodt(Twdsfl, Tdsn)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE wtdscu


SUBROUTINE wtddel(Wdmsfl, Dsn, Deldat, Allflg, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  delete all data following a specified date in the given
   !  data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, DIMENSION(6), INTENT(IN) :: Deldat
   INTEGER, INTENT(IN) :: Allflg
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DELDAT - delete from date array
   !  ALLFLG - delete all flag, 0 - only delete group
   !  1 - all data after date
   !  RETCOD - return code
   !  0 - everything is O.K.
   !  -6 - no data present
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -14 - date specified not within valid range for data set
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range
   !  -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addafg, badjfg, drec, gpflg, grdlct, grpdel, grpend, grpind, i, nrec, pdat, rind, &
         & sbks, scmp, scnt, sgrp, spos, squa, srec, stspt, stst, stun, vbtime
   INTEGER, DIMENSION(6) :: enddat, gpedat, gpsdat, sdat
   INTEGER(KIND=INT32) :: grpptr, i4tmp, i4zro, lnov, sfree, sgnov, snov, tnov
   REAL :: sfil, stolr, sval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcdl, wdrcgo
   INTEGER(KIND=INT32), EXTERNAL :: wbcwcl, wdptcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timdfx, wdmodt, wdptsp, wdrcup, wtegrp, wtfndg, wtfndt, wtnwbk, wtskvl

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   addafg = 0
   vbtime = 0
   badjfg = 0
   gpflg = 2
   i4zro = 0
   grdlct = 0

   !  get end date for data
   CALL wtfndt(Wdmsfl, Dsn, gpflg, drec, sdat, enddat, Retcod)
   !  are we deleting any data
   i = timchk(Deldat, enddat)
   IF (i == 1) THEN
      !     figure out how much time is being deleted
      CALL timdfx(Deldat, enddat, sgnov, stun, stst)

      !     figure out which groups to delete
      CALL wtfndg(Wdmsfl, Dsn, gpflg, Deldat, stst, stun, sgnov, drec, sfil, sgrp, stolr, stspt, &
            & grpdel, grpend, gpsdat, sdat, Retcod)

      IF (Retcod == 0) THEN
         !        lets do the delete
         IF (timchk(Deldat, gpsdat) == 0 .OR. Allflg == 1) THEN
            !           on group boundary or deleting everything,
            !           delete whole group or first one with data
            rind = wdrcgo(Wdmsfl, drec)
            Loop_1_1: DO
               grpptr = WIbuff(grpdel, rind)
               IF (grpptr == i4zro) THEN
                  !                 nothing in current group, try next one
                  grpdel = grpdel + 1
               ELSE
                  CALL wdptsp(grpptr, srec, spos)
               END IF
               IF (grpptr/=i4zro) THEN
                  !                 increment number of groups deleted counter
                  grpdel = grpdel - 1
                  EXIT Loop_1_1
               END IF
            END DO Loop_1_1
         ELSE
            !           skip to where delete starts
            CALL wtskvl(Wdmsfl, grpdel, gpsdat, Deldat, drec, sfil, sgrp, badjfg, addafg, vbtime, &
                  & srec, sbks, spos, snov, sval, sval, stst, stun, scmp, squa, scnt, sdat, &
                  & Retcod)
            IF (Retcod == 0) THEN
               IF (scnt == 1) THEN
                  !                 at beginning of block BLOCK, DELETE IT ALL
                  spos = sbks
               ELSE
                  !                 save part of block
                  snov = scnt - 1
                  rind = wdrcgo(Wdmsfl, srec)
                  WIbuff(sbks, rind) = wbcwcl(snov, stst, stun, scmp, squa)
                  CALL wdrcup(Wdmsfl, rind)
                  IF (scmp == 1) spos = spos + 1
               END IF
               !              fill rest of group with undefined values
               !              find end of group
               CALL wtegrp(sdat, sgrp, gpedat)
               scmp = 1
               squa = 31
               !              figure out how much time left in group
               CALL timdfx(sdat, gpedat, tnov, stun, stst)
               i4tmp = 32767
               Loop_1_2: DO

                  lnov = tnov
                  IF (lnov > i4tmp) lnov = i4tmp
                  CALL wtnwbk(Wdmsfl, srec, spos, sbks)
                  rind = wdrcgo(Wdmsfl, srec)
                  WIbuff(sbks, rind) = wbcwcl(lnov, stst, stun, scmp, squa)
                  WRbuff(spos, rind) = sfil
                  spos = spos + 1
                  tnov = tnov - lnov
                  IF (tnov <= i4zro) THEN
                     !                    write out revised record
                     CALL wdrcup(Wdmsfl, rind)
                     EXIT Loop_1_2
                  END IF
               END DO Loop_1_2
            END IF
         END IF
      END IF

      IF (Retcod == 0) THEN
         !        fix directory
         rind = wdrcgo(Wdmsfl, drec)
         !        fix group pointers to show no data
         DO grpind = grpdel + 1, grpend
            IF (WIbuff(grpind, rind) > 0) grdlct = grdlct + 1
            WIbuff(grpind, rind) = 0
         END DO
         !        update free pos and number of groups
         sfree = wdptcl(srec, spos)
         pdat = WIbuff(11, rind)
         WIbuff(pdat, rind) = WIbuff(pdat, rind) - grdlct
         WIbuff(pdat + 1, rind) = sfree
         !        update directory
         CALL wdrcup(Wdmsfl, rind)

         !        get record where data to delete starts
         rind = wdrcgo(Wdmsfl, srec)
         !        zero out rest of current record
         DO i = spos, 512
            WIbuff(i, rind) = 0
         END DO
         !        update retcord
         CALL wdrcup(Wdmsfl, rind)
         nrec = WIbuff(4, rind)

         IF (nrec > 0) THEN
            Loop_1_3: DO
               !              delete any and all records which follow
               srec = nrec
               nrec = wdrcdl(Wdmsfl, srec)
               IF (nrec <= 0) EXIT Loop_1_3
            END DO Loop_1_3
         END IF
      END IF

      !     set dataset modification date attribute
      CALL wdmodt(Wdmsfl, Dsn)
   END IF

END SUBROUTINE wtddel


SUBROUTINE wtegrp(Dat, Tgroup, Egrdat)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines end of group which contains a given date,
   !  if at group boundary, returns date of end of group

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, DIMENSION(6), INTENT(IN) :: Dat
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Egrdat

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DAT    - current date array
   !  TGROUP - group time unit
   !  EGRDAT - end of group date array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 6
   j = -999
   CALL zipi(i, j, Egrdat)

   SELECT CASE (Tgroup)
   CASE (1)
   CASE (2)
   CASE (3)

      !     hour pointer
      Egrdat(1) = Dat(1)
      Egrdat(2) = Dat(2)
      Egrdat(3) = Dat(3)
      !     always increment hour for end of group
      Egrdat(4) = Dat(4) + 1
      IF (Egrdat(4) > 24) THEN
         !        new day
         Egrdat(4) = 1
         Egrdat(3) = Egrdat(3) + 1
         IF (Egrdat(3) > daymon(Egrdat(1), Egrdat(2))) THEN
            !           new month
            Egrdat(3) = 1
            Egrdat(2) = Egrdat(2) + 1
            IF (Egrdat(2) > 12) THEN
               !              new year
               Egrdat(2) = 1
               Egrdat(1) = Egrdat(1) + 1
            END IF
         END IF
      END IF
   CASE (4)

      !     day pointer
      Egrdat(1) = Dat(1)
      Egrdat(2) = Dat(2)
      IF (Dat(4) == 24) THEN
         !        on boundary
         Egrdat(3) = Dat(3) + 1
         IF (Egrdat(3) > daymon(Egrdat(1), Egrdat(2))) THEN
            !           new month
            Egrdat(3) = 1
            Egrdat(2) = Egrdat(2) + 1
            IF (Egrdat(2) > 12) THEN
               !              new year
               Egrdat(2) = 1
               Egrdat(1) = Egrdat(1) + 1
            END IF
         END IF
      ELSE
         Egrdat(3) = Dat(3)
      END IF
      Egrdat(4) = 24
   CASE (5)

      !     month pointer
      Egrdat(1) = Dat(1)
      Egrdat(2) = Dat(2)
      IF (Dat(3) == daymon(Dat(1), Dat(2)) .AND. Dat(4) == 24) THEN
         !        on boundary
         Egrdat(2) = Egrdat(2) + 1
         IF (Egrdat(2) > 12) THEN
            !           new year
            Egrdat(2) = 1
            Egrdat(1) = Egrdat(1) + 1
         END IF
      END IF
      Egrdat(3) = daymon(Egrdat(1), Egrdat(2))
      Egrdat(4) = 24
   CASE (6)

      !     year pointer
      Egrdat(1) = Dat(1)
      !         on boundary
      IF (Dat(2) == 12 .AND. Dat(3) == 31 .AND. Dat(4) == 24) Egrdat(1) = Egrdat(1) + 1
      Egrdat(2) = 12
      Egrdat(3) = 31
      Egrdat(4) = 24
   CASE (7)

      !     century pointers
      IF (mod(Dat(1) + 1, 100) == 0 .AND. Dat(2) == 12 .AND. Dat(3) == 31 .AND. Dat(4) == 24) THEN
         !        on boundary
         Egrdat(1) = Dat(1) + 100
      ELSE
         Egrdat(1) = ((Dat(1) / 100) + 1) * 100 - 1
      END IF
      Egrdat(2) = 12
      Egrdat(3) = 31
      Egrdat(4) = 24
      !     second group pointers are not supported

      !     minute group pointers are not supported
   END SELECT

   Egrdat(5) = 0
   Egrdat(6) = 0

END SUBROUTINE wtegrp


SUBROUTINE wtsgrp(Dat, Tgroup, Sgrdat)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determines start of group which contains given date,
   !  if at group boundary, returns given date

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, DIMENSION(6), INTENT(IN) :: Dat
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Sgrdat

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DAT    - current date array
   !  TGROUP - group time unit
   !  SGRDAT - start of group date array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 6
   j = -999
   CALL zipi(i, j, Sgrdat)

   SELECT CASE (Tgroup)
   CASE (1)
   CASE (2)
   CASE (3)

      !     hour pointers
      Sgrdat(1) = Dat(1)
      Sgrdat(2) = Dat(2)
      Sgrdat(3) = Dat(3)
      Sgrdat(4) = Dat(4)
      IF (Sgrdat(4) == 0) THEN
         !        back a day
         Sgrdat(4) = 24
         Sgrdat(3) = Sgrdat(3) - 1
         IF (Sgrdat(3) == 0) THEN
            !           back a month
            Sgrdat(2) = Sgrdat(2) - 1
            IF (Sgrdat(2) == 0) THEN
               !              back a year
               Sgrdat(2) = 12
               Sgrdat(1) = Sgrdat(1) - 1
            END IF
            Sgrdat(3) = daymon(Sgrdat(1), Sgrdat(2))
         END IF
      END IF
   CASE (4)

      !     day pointers
      Sgrdat(1) = Dat(1)
      Sgrdat(2) = Dat(2)
      IF (Dat(4) == 24) THEN
         !        on boundary
         Sgrdat(3) = Dat(3)
      ELSE
         Sgrdat(3) = Dat(3) - 1
         IF (Sgrdat(3) == 0) THEN
            !           back a month
            Sgrdat(2) = Sgrdat(2) - 1
            IF (Sgrdat(2) == 0) THEN
               !              back a year
               Sgrdat(2) = 12
               Sgrdat(1) = Sgrdat(1) - 1
            END IF
            Sgrdat(3) = daymon(Sgrdat(1), Sgrdat(2))
         END IF
      END IF
      Sgrdat(4) = 24
   CASE (5)

      !     month pointers
      Sgrdat(1) = Dat(1)
      IF (Dat(3) == daymon(Dat(1), Dat(2)) .AND. Dat(4) == 24) THEN
         !        on a boundary
         Sgrdat(2) = Dat(2)
      ELSE
         Sgrdat(2) = Dat(2) - 1
         IF (Sgrdat(2) == 0) THEN
            !           back a year
            Sgrdat(2) = 12
            Sgrdat(1) = Sgrdat(1) - 1
         END IF
      END IF
      Sgrdat(3) = daymon(Sgrdat(1), Sgrdat(2))
      Sgrdat(4) = 24
   CASE (6)

      !     year pointer
      IF (Dat(2) == 12 .AND. Dat(3) == 31 .AND. Dat(4) == 24) THEN
         !        on year boundary
         Sgrdat(1) = Dat(1)
      ELSE
         Sgrdat(1) = Dat(1) - 1
      END IF
      Sgrdat(2) = 12
      Sgrdat(3) = 31
      Sgrdat(4) = 24
   CASE (7)

      !     century pointer
      IF (mod(Dat(1) + 1, 100) == 0 .AND. Dat(2) == 12 .AND. Dat(3) == 31 .AND. Dat(4) == 24) THEN
         !        on the boundary
         Sgrdat(1) = Dat(1)
      ELSE
         Sgrdat(1) = (Dat(1) / 100) * 100 - 1
      END IF
      Sgrdat(2) = 12
      Sgrdat(3) = 31
      Sgrdat(4) = 24
      !     second gorup pointers not supported

      !     minute group pointers not supported
   END SELECT

   Sgrdat(5) = 0
   Sgrdat(6) = 0

END SUBROUTINE wtsgrp


SUBROUTINE wdatcp(Odat, Ndat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(6) :: Odat
   INTEGER, INTENT(OUT), DIMENSION(6) :: Ndat
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !  copies an old array date into a new one

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ODAT   - from date array
   !  NDAT   - to date array

   !  + + + LOCAL VARIABLES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 6
      Ndat(i) = Odat(i)
   END DO

END SUBROUTINE wdatcp


SUBROUTINE wtdate(Wdmfl, Dsncnt, Dsn, Cmmxfg, Sdate, Edate, Errcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Find common or maximum period with data from a list of
   !  time-series data sets on a WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, DIMENSION(Dsncnt), INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Cmmxfg
   INTEGER, DIMENSION(6), INTENT(OUT) :: Sdate
   INTEGER, DIMENSION(6), INTENT(OUT) :: Edate
   INTEGER, INTENT(INOUT) :: Errcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMFL  - WDM file unit number
   !  DSNCNT - number of data sets
   !  DSN    - array of data-set numbers for timeseries
   !  CMMXFG - common(1) or maximum(2) period flag
   !  SDATE  - starting date (yr...sec)
   !  EDATE  - ending date (yr...sec)
   !  ERRCOD - error code 0 = ok, 2 = end before start, other - bad date
   !  return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: l0, l2, l3, l6

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: drec, flg, gpflg, ick, n, retcod
   INTEGER, DIMENSION(6, 2) :: ed, sd
   INTEGER, DIMENSION(6) :: temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA l0, l2, l3, l6/0, 2, 3, 6/

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, copyi, dlimit, wtfndt, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Errcod = 0
   gpflg = 0
   CALL zipi(l3, l0, sd(4, 1))
   CALL zipi(l3, l0, ed(4, 1))
   sd(1, 1) = 1000
   ed(1, 1) = 9999
   sd(2, 1) = 1
   sd(3, 1) = 1
   ed(2, 1) = 12
   ed(3, 1) = 31

   DO n = 1, Dsncnt
      !     determine start and end dates
      CALL wtfndt(Wdmfl, Dsn(n), gpflg, drec, sd(1, 2), ed(1, 2), retcod)
      IF (retcod == 0) THEN
         !        compare start dates
         IF (Cmmxfg == 1 .OR. n == 1) THEN
            !           common period or first time thru, later start date
            flg = 2
         ELSE
            !           max period, earlier start date
            flg = 1
         END IF
         CALL dlimit(sd, l2, flg, temp)
         CALL copyi(l6, temp, sd(1, 1))
         !        compare end dates
         IF (Cmmxfg == 1 .OR. n == 1) THEN
            !           common period or first time thru, earlier end date
            flg = 1
         ELSE
            !           max period, later start date
            flg = 2
         END IF
         CALL dlimit(ed, l2, flg, temp)
         CALL copyi(l6, temp, ed(1, 1))
      ELSE
         Errcod = retcod
      END IF
   END DO

   !  check final
   IF (Errcod == 0) THEN
      !     compare final start and end dates
      CALL ckdate(sd(1, 1), ed(1, 1), ick)
      !         end before start
      IF (ick == 1) Errcod = 2
   END IF

   CALL copyi(l6, sd, Sdate)
   CALL copyi(l6, ed, Edate)

END SUBROUTINE wtdate


SUBROUTINE wdatim(Wdmsfl, Dsn, Strt, Stop, Tstep, Tcode, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Gets the start and end dates of the data in a time series data set
   !  and the time step of the data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, DIMENSION(6), INTENT(OUT) :: Strt
   INTEGER, DIMENSION(6), INTENT(OUT) :: Stop
   INTEGER, INTENT(OUT) :: Tstep
   INTEGER, INTENT(OUT) :: Tcode
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data set number
   !  STRT   - start of record
   !  STOP   - end of record
   !  TSTEP  - time step of data, in TCODE units
   !  TCODE  - time units of data
   !  1 - second        4 - day
   !  2 - minute        5 - month
   !  3 - hour          6 - year
   !  RETCOD - return code
   !  0 - all information successfully retrieved
   !  -6 - no data in the data set
   !  -81 - data set does not exist
   !  -82 - data set is not a time-series data set
   !  -107 - one or more attributes not present in data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: gpflg, zero

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: drec, flag, indx, len, retc
   INTEGER, DIMENSION(1) :: ival

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA gpflg, zero/1, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL wdbsgi, wtfndt, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   !  get period of record
   CALL wtfndt(Wdmsfl, Dsn, gpflg, drec, Strt, Stop, retc)
   IF (retc == -81 .OR. retc == -82) THEN
      !     data set does not exist or is wrong type
      Retcod = retc
      len = 6
      CALL zipi(len, zero, Strt)
      CALL zipi(len, zero, Stop)
      Tstep = 0
      Tcode = 0
   ELSE
      !     data set does exist
      IF (retc == -6) THEN
         !        no data in data set
         Retcod = retc
         len = 6
         CALL zipi(len, zero, Strt)
         CALL zipi(len, zero, Stop)
      END IF
      flag = 0
      !     get time step
      len = 1
      indx = 33
      CALL wdbsgi(Wdmsfl, Dsn, indx, len, ival, retc)
      IF (retc == -107) THEN
         !        time step not present
         Tstep = 0
         flag = 1
      ELSE
         Tstep = ival(1)
      END IF
      !     get time units
      indx = 17
      CALL wdbsgi(Wdmsfl, Dsn, indx, len, ival, retc)
      IF (retc == -107) THEN
         !        time code not present
         Tcode = 0
         flag = 1
      ELSE
         Tcode = ival(1)
      END IF
      !         missing some attributes
      IF (flag == 1 .AND. Retcod/=-6) Retcod = -107
   END IF

END SUBROUTINE wdatim


SUBROUTINE wdainf(Wdmsfl, Dsn, Numi, Numr, Indxi, Indxr, Dates, Atribi, Atribr, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine gets general atribute information about a time-series
   !  data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Numi
   INTEGER, INTENT(IN) :: Numr
   INTEGER, DIMENSION(*), INTENT(IN) :: Indxi
   INTEGER, DIMENSION(*), INTENT(IN) :: Indxr
   INTEGER, DIMENSION(6, 2), INTENT(OUT) :: Dates
   INTEGER, DIMENSION(*), INTENT(OUT) :: Atribi
   REAL, DIMENSION(*), INTENT(OUT) :: Atribr
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data set number
   !  NUMI   - number of integer attributes to retrieve
   !  NUMR   - number of real attributes to retrieve
   !  INDXI  - array of index numbers of the integer attributes
   !  INDXR  - array of index numbers of the real attributes
   !  DATES  - period of available record
   !  (_,1) - start of record
   !  (_,2) - end of record
   !  ATRIBI - array of retrieved integer attributes,
   !  -999 returned if not present in data set
   !  ATRIBR - array of retrieved real attributes
   !  -999. returned if not present in data set
   !  RETCOD - return code
   !  0 - all information successfully retrieved
   !  -6 - no data in the data set
   !  -81 - data set does not exist
   !  -82 - data set is not a time-series data set
   !  -107 - one or more attributes not present in data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: gpflg, missi, zero
   REAL, SAVE :: missr

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: drec, flag, len, n, retc

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA gpflg, zero, missi, missr/1, 0, -999, -999.0/

   !  + + + EXTERNALS + + +
   EXTERNAL wdbsgi, wdbsgr, wtfndt, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   !  get period of record
   CALL wtfndt(Wdmsfl, Dsn, gpflg, drec, Dates(1, 1), Dates(1, 2), retc)
   IF (retc == -81 .OR. retc == -82) THEN
      !     data set does not exist or is wrong type
      Retcod = retc
      len = 12
      CALL zipi(len, zero, Dates)
      IF (Numi > 0) CALL zipi(Numi, missi, Atribi)
      IF (Numr > 0) CALL zipr(Numr, missr, Atribr)
   ELSE
      !     data set does exist
      IF (retc == -6) THEN
         !        no data in data set
         len = 12
         CALL zipi(len, zero, Dates)
         Retcod = -6
      END IF
      flag = 0
      IF (Numi > 0) THEN
         !        get integer attribute values
         len = 1
         DO n = 1, Numi
            CALL wdbsgi(Wdmsfl, Dsn, Indxi(n), len, Atribi(n), retc)
            IF (retc == -107) THEN
               !              attribute not present on this data set
               Atribi(n) = -999
               flag = 1
            END IF
         END DO
      END IF
      IF (Numr > 0) THEN
         !        get real attribute values
         len = 1
         DO n = 1, Numr
            CALL wdbsgr(Wdmsfl, Dsn, Indxr(n), len, Atribr(n), retc)
            IF (retc == -107) THEN
               !              attribute not present on this data set
               Atribr(n) = -999.0
               flag = 1
            END IF
         END DO
      END IF
      !         missing some attributes
      IF (flag == 1 .AND. Retcod/=-6) Retcod = -107
   END IF

END SUBROUTINE wdainf
