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


! SUBROUTINE wtdscu is unused by hspf90 and was moved to 'unused_by_hspf90/WDTMS2.F90'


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


! SUBROUTINE wtdate is unused by hspf90 and was moved to 'unused_by_hspf90/WDTMS2.F90'


! SUBROUTINE wdatim is unused by hspf90 and was moved to 'unused_by_hspf90/WDTMS2.F90'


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
