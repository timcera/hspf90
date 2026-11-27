!

SUBROUTINE wstfgp(Wdmsfl, Dsn, Stdat, Rwflg, Grec, Gpos, Grpind, Drec, Dpos, Frac, Dimx, Dimy, &
      & Dimz, Dimdat, Dtype, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER, INTENT(IN) :: Rwflg
   INTEGER, INTENT(INOUT) :: Grec
   INTEGER, INTENT(INOUT) :: Gpos
   INTEGER, INTENT(INOUT) :: Grpind
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Drec
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Dpos
   REAL, INTENT(INOUT), DIMENSION(2) :: Frac
   INTEGER, INTENT(INOUT) :: Dimx
   INTEGER, INTENT(INOUT) :: Dimy
   INTEGER, INTENT(INOUT) :: Dimz
   INTEGER, INTENT(INOUT) :: Dimdat
   INTEGER :: Dtype
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: blklen, cnov, dstyp, epos, erec, gind, grpcnt, grpnov, grptst, grptun, i, i1, j, &
         & lind, lpos, lrec, nind, npos, nrec, pdat, tnov1, tnov2
   INTEGER, DIMENSION(6) :: grpdat, tmpdat, tmpdt2
   INTEGER, EXTERNAL :: timchk, wdptcl, wdrcgo, wdrcgx
   EXTERNAL timadd, timdif, wdatsp, wdptsp, wdrcup, wdschk, wstdim, wstfdt, wstgsp
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  ** not normally used by application programmers **
   !  ** arguments subject to change                  **
   !  find space time data within a data set, return pointers to it

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Starting date for data
   !  RWFLG  - Read/write flag, 1-read, 2-write
   !  GREC   - Starting record for group
   !  GPOS   - Starting position for group
   !  GRPIND - Group index number
   !  DREC   - Starting record for data(1-before,2-after)
   !  DPOS   - Starting offset for data(1-before,2-after)
   !  FRAC   - Fraction of each data value to use(1-before,2-after)
   !  DIMX   - Max dimension in X direction
   !  DIMY   - Max dimension in Y direction
   !  DIMZ   - Max dimension in Z direction
   !  DIMDAT - Size of data value(words)(integer or real-1, double-2)
   !  DTYPE  - Type of data,1-int,2-real,3-double
   !  RETCOD - Return code
   !  0 - data found
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + INTRINSICS + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   Drec(1) = 0
   Dpos(1) = 0
   Drec(2) = 0
   Dpos(2) = 0
   Frac(1) = 0.0
   Frac(2) = 0.0
   Grec = 0
   Gpos = 0
   Grpind = 0
   Dimx = 0
   Dimy = 0
   Dimz = 0
   Dimdat = 0
   Dtype = 0
   !  does data set exist and is it space time?
   dstyp = 7
   CALL wdschk(Wdmsfl, Dsn, dstyp, lrec, grpcnt, Retcod)
   IF (Retcod == 0) THEN
      !     data set exists and is space time
      IF (grpcnt == 0) THEN
         !        no data present
         Retcod = -40
      ELSE
         !        get label
         lind = wdrcgo(Wdmsfl, lrec)
         !        data-set dimensions and type
         CALL wstdim(WIbuff(1, lind), Dimx, Dimy, Dimz, Dimdat, Dtype)
         !        look for data we want
         pdat = WIbuff(11, lind)
         lpos = pdat - 1
         Grpind = 0
         Loop_1_2: DO
            !           loop to look for group containing specified data
            Grpind = Grpind + 1
            i = Grpind
            lpos = lpos + 3
            CALL wdatsp(WIbuff(lpos, lind), grpdat)
            CALL wstgsp(WIbuff(lpos + 1, lind), grpdat(5), grpdat(6), grptun, grptst, grpnov)
            j = timchk(grpdat, Stdat)
            IF (j == 0) THEN
               !              on a group boundary
               IF (grptun > 0) THEN
                  !                 whoops, should have caught value at end of last block
                  !                 data group must be missing
                  Retcod = -39
               ELSE
                  !                 dummy initial boundary block, on it exactly
                  Frac(1) = 1.0
                  Frac(2) = 0.0
                  !                 find start position of data
                  cnov = 1
                  CALL wdptsp(WIbuff(lpos + 2, lind), Grec, Gpos)
                  CALL wstfdt(Wdmsfl, Grec, Gpos, cnov, erec, epos, Drec(1), Dpos(1))
                  !                 force exit from group loop
                  i = grpcnt
               END IF
            ELSE IF (j > 0) THEN
               !              may be in correct group, check end
               CALL timdif(grpdat, Stdat, grptun, grptst, cnov)
               IF (cnov == 0 .AND. grptun > 0) THEN
                  !                 in between last value of prev group and first value of
                  !                 this group
                  j = timchk(grpdat, tmpdat)
                  IF (j == 0) THEN
                     !                    no space between groups
                     cnov = 1
                     !                    after data position in this group
                     CALL wdptsp(WIbuff(lpos + 2, lind), Grec, Gpos)
                     CALL wstfdt(Wdmsfl, Grec, Gpos, cnov, erec, epos, Drec(2), Dpos(2))
                     !                    determine frac of each block by comparing secords
                     CALL timdif(tmpdat, Stdat, i1, i1, tnov1)
                     CALL timadd(tmpdat, grptun, grptst, i1, tmpdt2)
                     CALL timdif(tmpdat, tmpdt2, i1, i1, tnov2)
                     Frac(2) = float(tnov1) / float(tnov2)
                     Frac(1) = 1.0 - Frac(2)
                  ELSE
                     !                    missing part of time required
                     Retcod = -38
                  END IF
                  i = grpcnt
               ELSE IF (cnov <= grpnov) THEN
                  !                 this a the group we want
                  IF (cnov == 0) cnov = 1
                  !                 find the position of start (or all) of data
                  CALL wdptsp(WIbuff(lpos + 2, lind), Grec, Gpos)
                  CALL wstfdt(Wdmsfl, Grec, Gpos, cnov, erec, epos, Drec(1), Dpos(1))
                  !                 what fraction is needed
                  CALL timadd(grpdat, grptun, grptst, cnov, tmpdat)
                  j = timchk(Stdat, tmpdat)
                  IF (j == 0) THEN
                     !                    right on the boundary
                     Frac(1) = 1.0
                     Frac(2) = 0.0
                  ELSE IF (grptun > 0) THEN
                     !                    in a real group
                     cnov = cnov + 1
                     IF (cnov <= grpnov) THEN
                        !                       after data position also in this group
                        CALL wstfdt(Wdmsfl, Grec, Gpos, cnov, erec, epos, Drec(2), Dpos(2))
                        !                       determine frac of each block by comparing secords
                        CALL timdif(tmpdat, Stdat, i1, i1, tnov1)
                        CALL timadd(tmpdat, grptun, grptst, i1, tmpdt2)
                        CALL timdif(tmpdat, tmpdt2, i1, i1, tnov2)
                        Frac(2) = float(tnov1) / float(tnov2)
                        Frac(1) = 1.0 - Frac(2)
                     ELSE
                        !                       were in first part of next group
                        Frac(1) = 0.0
                     END IF
                  END IF
                  !                 we have what we need
                  IF (Frac(1) > 0.0) i = grpcnt
               END IF
            ELSE
               !              no data available
               Retcod = -37
               IF (Frac(1) > 0) i = grpcnt
            END IF
            IF (i >= grpcnt) THEN

               IF (Drec(1) == 0 .AND. Retcod == 0) THEN
                  !                 no data exists, but the group does
                  IF (Rwflg == 1) THEN
                     !                    no data to read
                     Retcod = -41
                  ELSE
                     !                    where is free space for this group
                     gind = wdrcgo(Wdmsfl, Grec)
                     CALL wdptsp(WIbuff(Gpos + 1, gind), Drec(1), Dpos(1))
                     !                    make space for data starting at free position
                     blklen = Dimx * Dimy * Dimz * Dimdat
                     nrec = Drec(1)
                     npos = Dpos(1) + blklen
                     IF (npos > 512) THEN
                        j = 0
                        Loop_2_1: DO
                           !                          need more records for this block
                           nind = wdrcgx(Wdmsfl, j, nrec)
                           nrec = REcno(nind)
                           npos = npos - 508
                           IF (npos <= 512) EXIT Loop_2_1
                        END DO Loop_2_1
                     END IF
                     !                    add to block counter
                     gind = wdrcgo(Wdmsfl, Grec)
                     WIbuff(Gpos, gind) = WIbuff(Gpos, gind) + 1
                     WIbuff(Gpos + 1, gind) = wdptcl(nrec, npos)
                     IF (Grec/=erec) THEN
                        !                       save the revised general block info now
                        CALL wdrcup(Wdmsfl, gind)
                        gind = wdrcgo(Wdmsfl, erec)
                     END IF
                     !                    fix pointer to new block
                     WIbuff(epos, gind) = wdptcl(Drec(1), Dpos(1))
                     CALL wdrcup(Wdmsfl, gind)
                  END IF
               ELSE IF (Frac(2) > 0.0 .AND. Drec(2) == 0) THEN
                  !             missing needed following data for a get
                  IF (Rwflg == 1) Retcod = -36
               END IF
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
      END IF
   END IF

END SUBROUTINE wstfgp


SUBROUTINE wstfdt(Wdmsfl, Grec, Gpos, Goff, Erec, Epos, Drec, Dpos)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Grec
   INTEGER, INTENT(IN) :: Gpos
   INTEGER, INTENT(IN) :: Goff
   INTEGER :: Erec
   INTEGER, INTENT(INOUT) :: Epos
   INTEGER :: Drec
   INTEGER :: Dpos
   !
   ! Local variable declarations
   !
   INTEGER :: eind
   INTEGER, EXTERNAL :: wdrcgo
   EXTERNAL wdptsp
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  ** not normally used by application programmers **
   !  ** arguments subject to change                  **
   !  find start position of data from group pointer

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  GREC   - Start of group record
   !  GPOS   - Start of group position
   !  GOFF   - Offset to block containing data desired
   !  EREC   - Pointer to data record
   !  EPOS   - Pointer to data position
   !  DREC   - Start of data record
   !  DPOS   - Start of data position

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   !  get record where data block pointers start
   eind = wdrcgo(Wdmsfl, Grec)
   Erec = Grec
   Epos = Gpos + Goff + 1
   IF (Epos > 512) THEN
      Loop_1_1: DO
         !        data pointer on a later record
         Erec = WIbuff(4, eind)
         eind = wdrcgo(Wdmsfl, Erec)
         Epos = Epos - 508
         IF (Epos <= 512) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (WIbuff(Epos, eind) > 0) THEN
      !     calc actual pointer to data values
      CALL wdptsp(WIbuff(Epos, eind), Drec, Dpos)
   ELSE
      !     no data in block
      Drec = 0
      Dpos = 0
   END IF

END SUBROUTINE wstfdt


SUBROUTINE wstagp(Wdmsfl, Dsn, Ngpdat, Ngptun, Ngptst, Ngpnov, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Ngpdat
   INTEGER :: Ngptun
   INTEGER :: Ngptst
   INTEGER :: Ngpnov
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dind, dpos, drec, dstyp, eind, epos, erec, grpcnt, grpnov, grptst, grptun, i, j, j1, &
         & j2, lind, lpos, lrec, mxgrp, pdat, pdatv, sapos, sdfree, tsprec
   INTEGER, DIMENSION(6) :: grpdat, grpedt, ngpedt
   INTEGER, EXTERNAL :: timchk, wdatcl, wdptcl, wdrcgo, wdrcgx, wdsasv, wstgcl
   EXTERNAL timadd, wdatsp, wdptsp, wdrcup, wdschk, wstgsp
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  add a group to a space time data set, physically allocate space for it

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  NGPDAT - Starting date for group
   !  NGPTUN - Time units for group
   !  NGPTST - Time step for group
   !  NGPNOV - Number of timesteps in group
   !  RETCOD - Return code
   !  0 - group added
   !  -42 - overlap an existing group
   !  -43 - can't add another space time group
   !  -46 - bad space time group specification parameter
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + INTRINSICS + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0

   IF (Ngptun < 1 .OR. Ngptun > 7 .OR. Ngptst < 1 .OR. Ngptst > 63 .OR. Ngpnov < 1) THEN
      !     may have bad input paramter
      !         yup, a bad input parameter
      IF (Ngptun/=0 .OR. Ngptst/=0 .OR. Ngpnov/=1) Retcod = -46
   END IF

   IF (Retcod == 0) THEN
      !     check data-set details
      dstyp = 7
      CALL wdschk(Wdmsfl, Dsn, dstyp, lrec, grpcnt, Retcod)
   END IF

   IF (Retcod == 0) THEN
      !     data set exists and is space time
      lind = wdrcgo(Wdmsfl, lrec)
      pdat = WIbuff(11, lind)
      !     determine end of new group
      CALL timadd(Ngpdat, Ngptun, Ngptst, Ngpnov, ngpedt)
      IF (grpcnt > 0) THEN
         !        data present, room for another group?
         pdatv = WIbuff(12, lind)
         mxgrp = (pdatv - pdat - 2) / 3
         IF (grpcnt + 1 > mxgrp) THEN
            !           cant add another space time group
            Retcod = -43
         ELSE
            !           check for overlap
            lpos = pdat - 1
            i = 0
            Loop_1_1: DO
               !              loop to look for any group containing all or part of
               !              new group
               i = i + 1
               lpos = lpos + 3
               CALL wdatsp(WIbuff(lpos, lind), grpdat)
               CALL wstgsp(WIbuff(lpos + 1, lind), grpdat(5), grpdat(6), grptun, grptst, grpnov)
               !              determine end of existing group
               CALL timadd(grpdat, grptun, grptst, grpnov, grpedt)
               j1 = timchk(grpdat, Ngpdat)
               j2 = timchk(grpedt, ngpedt)
               IF (j1/=j2 .OR. j1 == 0) THEN
                  j2 = timchk(grpedt, Ngpdat)
                  IF (j1 == 0 .AND. j2 == 0) THEN
                     !                    may add group after a dummy group
                     Retcod = 0
                     i = i + 1
                     lpos = lpos + 3
                  ELSE
                     !                    overlap an existing group
                     Retcod = -42
                  END IF
               ELSE IF (j1 == 1) THEN
                  !                 may be a new group
                  j1 = timchk(grpedt, Ngpdat)
                  IF (j1 == -1) THEN
                     !                    also overlaps an existing group
                     Retcod = -42
                  ELSE IF (i == grpcnt) THEN
                     !                    a new group, set flag to add it
                     Retcod = 1
                     i = i + 1
                     lpos = lpos + 3
                  END IF
               ELSE IF (j1 == -1) THEN
                  !                 may be a new group
                  j1 = timchk(ngpedt, grpdat)
                  IF (j1 == -1) THEN
                     !                    overlaps an existing group
                     Retcod = -42
                  ELSE
                     !                    add a group between existing groups
                     Retcod = 1
                  END IF
               END IF
               IF (i >= grpcnt .OR. Retcod/=0) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
      ELSE
         !        no data present, add first group
         lpos = pdat + 2
         i = 1
      END IF
      IF (Retcod >= 0) THEN
         !        reset return code
         Retcod = 0
         !        add to group counter
         grpcnt = grpcnt + 1
         WIbuff(pdat, lind) = grpcnt
         IF (i < grpcnt) THEN
            !           move existing groups later than new one
            DO j = grpcnt, i + 1, -1
               j1 = pdat - 1 + (j * 3)
               WIbuff(j1, lind) = WIbuff(j1 - 3, lind)
               WIbuff(j1 + 1, lind) = WIbuff(j1 - 2, lind)
               WIbuff(j1 + 2, lind) = WIbuff(j1 - 1, lind)
            END DO
         END IF
         !        does new group start on a new record
         j = 31
         sapos = wdsasv(j, WIbuff(1, lind))
         IF (sapos > 0) THEN
            !           use attribute from label
            tsprec = WIbuff(sapos, lind)
            !             new group must start on new record
            IF (tsprec == 0) tsprec = 1
         ELSE
            !           no attribute, assume on
            tsprec = 1
         END IF
         sdfree = WIbuff(pdat + 1, lind)
         CALL wdptsp(sdfree, drec, dpos)
         IF (tsprec == 1 .OR. dpos == 0 .OR. dpos > 510) THEN
            !           start group on a new record
            j = 0
            dind = wdrcgx(Wdmsfl, j, drec)
            drec = REcno(dind)
            dpos = 5
         END IF
         !        save info about new group
         WIbuff(pdat, lind) = grpcnt
         WIbuff(lpos, lind) = wdatcl(Ngpdat)
         WIbuff(lpos + 1, lind) = wstgcl(Ngpdat(5), Ngpdat(6), Ngptun, Ngptst, Ngpnov)
         WIbuff(lpos + 2, lind) = wdptcl(drec, dpos)
         !        update label on wdm file
         CALL wdrcup(Wdmsfl, lind)
         !        add space for new groups pointers
         dind = wdrcgo(Wdmsfl, drec)
         !        calc where data should start
         epos = dpos + 1 + Ngpnov
         erec = drec
         IF (epos > 512) THEN
            j = 0
            Loop_1_2: DO
               !              data pointer on a later record
               eind = wdrcgx(Wdmsfl, j, erec)
               erec = REcno(eind)
               epos = epos - 508
               IF (epos <= 512) EXIT Loop_1_2
            END DO Loop_1_2
         END IF
         !        be sure data starts on an even word
         IF (mod(epos, 2) == 1) epos = epos + 1
         !        be sure label still in memory
         lind = wdrcgo(Wdmsfl, lrec)
         !        pointer to free data space to store next group
         WIbuff(pdat + 1, lind) = wdptcl(erec, epos)
         CALL wdrcup(Wdmsfl, lind)
         !        be sure first data pointer still in memory
         dind = wdrcgo(Wdmsfl, drec)
         !        pointer to free data space to store next block
         WIbuff(dpos + 1, dind) = wdptcl(erec, epos)
         CALL wdrcup(Wdmsfl, dind)
      END IF
   END IF

END SUBROUTINE wstagp


SUBROUTINE wstdgp(Wdmsfl, Dsn, Stdate, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdate
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: blkcnt, dimdat, dimx, dimy, dimz, gind, gpos, grec, grpcnt, grpind, grpmin, grpnov, &
         & grpsec, grptst, grptun, i, j, lind, lrec, ltype, nxtrec, pdat, rwflg, sapos, totlen, &
         & tsprec
   INTEGER, DIMENSION(2) :: dpos, drec
   REAL, DIMENSION(2) :: frac
   INTEGER, EXTERNAL :: wdrcdl, wdrcgo, wdsasv
   EXTERNAL wddsck, wdrcup, wstfgp, wstgsp
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  delete group from a space time data set, free up space it uses

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDATE - Date in group to delete
   !  RETCOD - Return code
   !  0 - group deleted
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -42 - overlap an existing group
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + END SPECIFICATIONS + + +

   rwflg = 1
   !  does group exist?
   CALL wstfgp(Wdmsfl, Dsn, Stdate, rwflg, grec, gpos, grpind, drec, dpos, frac, dimx, dimy, dimz, &
         & dimdat, ltype, Retcod)
   IF (Retcod == 0 .OR. Retcod == -41) THEN
      !     group exists
      Retcod = 0
      !     get label
      CALL wddsck(Wdmsfl, Dsn, lrec, Retcod)
      lind = wdrcgo(Wdmsfl, lrec)
      !     check where new groups start
      j = 31
      sapos = wdsasv(j, WIbuff(1, lind))
      IF (sapos > 0) THEN
         !        use attribute from label
         tsprec = WIbuff(sapos, lind)
      ELSE
         !        no attribute, assume on
         tsprec = 1
      END IF
      IF (tsprec == 1) THEN
         !        ok to delete the group
         pdat = WIbuff(11, lind)
         grpcnt = WIbuff(pdat, lind)
         !        reduce group count
         WIbuff(pdat, lind) = WIbuff(pdat, lind) - 1
         !        how many values in group
         j = pdat + (grpind * 3)
         CALL wstgsp(WIbuff(j, lind), grpmin, grpsec, grptun, grptst, grpnov)
         IF (grpind < grpcnt) THEN
            !           move group pointers
            DO i = grpind + 1, grpcnt
               j = pdat - 1 + (i * 3)
               WIbuff(j - 3, lind) = WIbuff(j, lind)
               WIbuff(j - 2, lind) = WIbuff(j + 1, lind)
               WIbuff(j - 1, lind) = WIbuff(j + 2, lind)
            END DO
         END IF
         j = pdat - 1 + (grpcnt * 3)
         WIbuff(j, lind) = 0
         WIbuff(j + 1, lind) = 0
         WIbuff(j + 2, lind) = 0
         !        update label
         CALL wdrcup(Wdmsfl, lind)
         !        how many blocks
         gind = wdrcgo(Wdmsfl, grec)
         blkcnt = WIbuff(gpos, gind)
         !        delete data records
         totlen = (dimx * dimy * dimz * dimdat * blkcnt) + grpnov + 2
         Loop_1_1: DO
            nxtrec = wdrcdl(Wdmsfl, grec)
            grec = nxtrec
            totlen = totlen - 508
            IF (totlen <= 0 .OR. grec <= 0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE wstdgp


SUBROUTINE wstdim(Ibuff, Dimx, Dimy, Dimz, Dimdat, Dtype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, DIMENSION(512) :: Ibuff
   INTEGER, INTENT(OUT) :: Dimx
   INTEGER, INTENT(OUT) :: Dimy
   INTEGER, INTENT(OUT) :: Dimz
   INTEGER, INTENT(OUT) :: Dimdat
   INTEGER, INTENT(OUT) :: Dtype
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: ctmp
   INTEGER :: saind, sapos
   INTEGER, EXTERNAL :: wdsasv
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  determine dimensions a space time data set

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IBUFF  - Label of space time data set
   !  DIMX   - X dimension
   !  DIMY   - Y dimension
   !  DIMZ   - Z dimension
   !  DIMDAT - Data size (int-1,real-1,dprec-2)
   !  DTYPE  - Type of data(int-1,real-2,dprec-3)

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   saind = 266
   sapos = wdsasv(saind, Ibuff)
   IF (sapos > 0) THEN
      !     use attribute from label
      Dimx = Ibuff(sapos)
   ELSE
      !     default attribute
      Dimx = 1
   END IF

   saind = 267
   sapos = wdsasv(saind, Ibuff)
   IF (sapos > 0) THEN
      !     use attribute from label
      Dimy = Ibuff(sapos)
   ELSE
      !     default attribute
      Dimy = 1
   END IF

   saind = 268
   sapos = wdsasv(saind, Ibuff)
   IF (sapos > 0) THEN
      !     use attribute from label
      Dimz = Ibuff(sapos)
   ELSE
      !     default attribute
      Dimz = 1
   END IF

   saind = 265
   sapos = wdsasv(saind, Ibuff)
   IF (sapos > 0) THEN
      !     use attribute from label
      WRITE(ctmp, 99001) Ibuff(sapos)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(a4)
      IF (ctmp(1:1) == "D") THEN
         !        double precision
         Dimdat = 2
         Dtype = 3
      ELSE IF (ctmp(1:1) == "R") THEN
         !        real
         Dimdat = 1
         Dtype = 2
      ELSE
         !        integer
         Dimdat = 1
         Dtype = 1
      END IF
   ELSE
      !     default attribute(as integer)
      Dimdat = 1
      Dtype = 1
   END IF

END SUBROUTINE wstdim


SUBROUTINE wstgsu(Wdmsfl, Dsn, Grpind, Gsdat, Gedat, Gtun, Gtst, Gnov, Gfrac, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, INTENT(IN) :: Grpind
   INTEGER, DIMENSION(6) :: Gsdat
   INTEGER, DIMENSION(6) :: Gedat
   INTEGER :: Gtun
   INTEGER :: Gtst
   INTEGER :: Gnov
   REAL, INTENT(OUT) :: Gfrac
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dind, dpos, drec, dstyp, grpcnt, lind, lpos, lrec, nblk, pdat
   INTEGER, EXTERNAL :: wdrcgo
   EXTERNAL timadd, wdatsp, wdptsp, wdschk, wstgsp
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  summarize a group in a space time data set

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data set number
   !  GRPIND - Index of group to summarize
   !  GSDAT  - Start date of group
   !  GEDAT  - End date of group
   !  GTUN   - Group time units
   !  GTST   - Group time steps
   !  GNOV   - Number of values in group
   !  GFRAC  - Fraction of group containing data
   !  RETCOD - Return code
   !  0 - group summarized
   !  -49 - group doesn't exist
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + INTRINSICS + + +

   !  + + + END SPECIFICATIONS + + +

   !  does this space time data set exist
   dstyp = 7
   CALL wdschk(Wdmsfl, Dsn, dstyp, lrec, grpcnt, Retcod)
   IF (Retcod == 0) THEN
      !     data set exists and is space time
      IF (Grpind > grpcnt) THEN
         !        group doesn't exist
         Retcod = -49
      ELSE
         lind = wdrcgo(Wdmsfl, lrec)
         pdat = WIbuff(11, lind)
         lpos = pdat - 1 + (Grpind * 3)
         CALL wdatsp(WIbuff(lpos, lind), Gsdat)
         CALL wstgsp(WIbuff(lpos + 1, lind), Gsdat(5), Gsdat(6), Gtun, Gtst, Gnov)
         !        determine end of existing group
         CALL timadd(Gsdat, Gtun, Gtst, Gnov, Gedat)
         !        determine fraction full of data
         CALL wdptsp(WIbuff(lpos + 2, lind), drec, dpos)
         dind = wdrcgo(Wdmsfl, drec)
         nblk = WIbuff(dpos, dind)
         Gfrac = float(nblk) / float(Gnov)
      END IF
   END IF

END SUBROUTINE wstgsu


SUBROUTINE wstwnt(Wdmsfl, Dsn, Stdat, Rwflg, Dtype, Ndim, Numn, Basn, Skpn, Dpos, Dind, Dblk, &
      & Frac, Donfg, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ndim
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER :: Rwflg
   INTEGER, INTENT(IN) :: Dtype
   INTEGER, INTENT(IN), DIMENSION(Ndim) :: Numn
   INTEGER, INTENT(IN), DIMENSION(Ndim) :: Basn
   INTEGER, INTENT(IN), DIMENSION(Ndim) :: Skpn
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Dpos
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Dind
   INTEGER, INTENT(INOUT) :: Dblk
   REAL, DIMENSION(2) :: Frac
   INTEGER, INTENT(OUT) :: Donfg
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: blklen, curx, cury, curz, dimdat, dimx, dimy, dimz, dnum, lblk
   INTEGER :: dbl1, dbl2, gind, gpos, grec, j, ltype
   INTEGER, DIMENSION(2), SAVE :: drec
   INTEGER, EXTERNAL :: wdrcgo
   EXTERNAL wdrcup, wstfgp
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  determine next wdm space time data offset (from beginning of data)

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Date of data to get
   !  RWFLG  - Read/write flag(1-read,2-write)
   !  DTYPE  - Data type to get/put
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  DPOS   - Current data offset within record(1-before,2-after)
   !  DIND   - Current index of data record(1-before,2-after)
   !  DBLK   - Current offset within block
   !  FRAC   - Fraction of each data value to use(1-before,2-after)
   !  DONFG  - Done getting data
   !  RETCOD - Return code
   !  0 - offset found
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + INTRINSICS + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   Donfg = 0

   IF (Dblk == 0) THEN
      !     first time through
      CALL wstfgp(Wdmsfl, Dsn, Stdat, Rwflg, grec, gpos, gind, drec, Dpos, Frac, dimx, dimy, dimz, &
            & dimdat, ltype, Retcod)
      !         oops, types dont match
      IF (Dtype/=ltype) Retcod = -45
      IF (Retcod == 0) THEN
         !        data exists for the period specified,read/write it
         Dind(1) = wdrcgo(Wdmsfl, drec(1))
         IF (Frac(2) > 0.0 .AND. Rwflg == 1) THEN
            !           interpolation required to calculate value
            Dind(2) = wdrcgo(Wdmsfl, drec(2))
            dnum = 2
         ELSE
            !           writing to wdm or no interpolation required
            dnum = 1
         END IF
         blklen = dimx * dimy * dimz * dimdat
      ELSE
         !        get out with bad return code
         Donfg = 1
      END IF
   END IF

   IF (Retcod == 0) THEN
      !     point to the value specified
      IF (Ndim == 1) THEN
         !        only worry about x dimension
         IF (Dblk == 0) THEN
            !           first time through
            Dblk = (Basn(1) - 1) * dimdat + 1
            lblk = 0
            curx = 0
         ELSE
            !           additional time thru
            lblk = Dblk
            Dblk = Dblk + (Skpn(1) * dimdat)
         END IF
         !        increment counter of values got
         curx = curx + 1
         !           got all the data we need
         IF (curx >= Numn(1)) Donfg = 1
      ELSE IF (Ndim == 2) THEN
         !        x and y data
         IF (Dblk == 0) THEN
            !           first time through
            dbl1 = dimx * (Basn(2) - 1)
            Dblk = (dbl1 + Basn(1) - 1) * dimdat + 1
            lblk = 0
            curx = 1
            cury = 1
         ELSE
            !           additional time thru
            lblk = Dblk
            curx = curx + 1
            IF (Numn(1) == 1 .OR. mod(curx, Numn(1)) == 1) THEN
               !              finished a pass thru x, go to next y
               curx = 1
               cury = cury + 1
               dbl1 = dimx * (Basn(2) - 1 + Skpn(2) * (cury - 1))
               Dblk = (dbl1 + Basn(1) - 1) * dimdat + 1
            ELSE
               Dblk = Dblk + (Skpn(1) * dimdat)
            END IF
         END IF
         !        increment counter of values got
         !           got all the data we need
         IF (curx >= Numn(1) .AND. cury >= Numn(2)) Donfg = 1
      ELSE
         !        x,y,z data
         IF (Dblk == 0) THEN
            !           first time through
            dbl2 = dimy * (Basn(3) - 1)
            dbl1 = dimx * (Basn(2) - 1 + dbl2)
            Dblk = (dbl1 + Basn(1) - 1) * dimdat + 1
            lblk = 0
            curx = 1
            cury = 1
            curz = 1
         ELSE
            !           additional time thru
            lblk = Dblk
            curx = curx + 1
            IF (Numn(1) == 1 .OR. mod(curx, Numn(1)) == 1) THEN
               !              finished a pass thru x, go to next y
               curx = 1
               cury = cury + 1
               IF (Numn(2) == 1 .OR. mod(cury, Numn(2)) == 1) THEN
                  !                 finished a pass thru y, go to next z
                  cury = 1
                  curz = curz + 1
               END IF
               dbl2 = dimy * (Basn(3) - 1 + Skpn(3) * (curz - 1))
               dbl1 = dimx * (Basn(2) - 1 + Skpn(2) * (cury - 1) + dbl2)
               Dblk = (dbl1 + Basn(1) - 1) * dimdat + 1
            ELSE
               Dblk = Dblk + (Skpn(1) * dimdat)
            END IF
         END IF
         !        increment counter of values got
         !           got all the data we need
         IF (curx >= Numn(1) .AND. cury >= Numn(2) .AND. curz >= Numn(3)) Donfg = 1
      END IF

      IF (Dblk <= blklen .AND. Dblk > 0) THEN
         !        get the next values position
         DO j = 1, dnum
            !           may need to get position of 2 data values
            Dpos(j) = Dpos(j) + Dblk - lblk
            IF (Dpos(j) > 512) THEN
               !              move to next record
               !               save record we have been writing to
               IF (Rwflg == 2) CALL wdrcup(Wdmsfl, Dind(j))
               Loop_2_1: DO
                  !                 time to read next wdm record
                  drec(j) = WIbuff(4, Dind(j))
                  Dind(j) = wdrcgo(Wdmsfl, drec(j))
                  Dpos(j) = Dpos(j) - 508
                  IF (Dpos(j) <= 512) EXIT Loop_2_1
               END DO Loop_2_1
            ELSE IF (Dpos(j) < 5) THEN
               !              move back a record
               !               save record we have been writing to
               IF (Rwflg == 2) CALL wdrcup(Wdmsfl, Dind(j))
               Loop_2_2: DO
                  !                 time to read previous wdm record
                  drec(j) = WIbuff(3, Dind(j))
                  Dind(j) = wdrcgo(Wdmsfl, drec(j))
                  Dpos(j) = Dpos(j) + 508
                  IF (Dpos(j) >= 5) EXIT Loop_2_2
               END DO Loop_2_2
            END IF
         END DO
      ELSE
         !        trying to get/put more data than in block
         Donfg = 1
         Retcod = -44
      END IF
   END IF

   !  WRITE (*,2000) CURX,CURY,CURZ,DREC,DPOS,DBLK,FRAC
   !2000  FORMAT (8I8,F5.3)
END SUBROUTINE wstwnt


SUBROUTINE wstgti(Wdmsfl, Dsn, Stdat, Ndim, Numn, Basn, Skpn, Nval, Ibuff, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ndim
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER, DIMENSION(Ndim) :: Numn
   INTEGER, DIMENSION(Ndim) :: Basn
   INTEGER, DIMENSION(Ndim) :: Skpn
   INTEGER, INTENT(INOUT), DIMENSION(Nval) :: Ibuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dblk, donfg, dtype, i, rwflg
   INTEGER, DIMENSION(2) :: dind, dpos
   REAL, DIMENSION(2) :: frac
   EXTERNAL wstwnt
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  get integer space time data

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Date of data to get
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  NVAL   - Total number of values to get
   !  IBUFF  - Buffer to put values in
   !  RETCOD - Return code
   !  0 - data retrieved
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   rwflg = 1
   dtype = 1
   i = 0
   dblk = 0
   Loop_1_1: DO
      i = i + 1
      CALL wstwnt(Wdmsfl, Dsn, Stdat, rwflg, dtype, Ndim, Numn, Basn, Skpn, dpos, dind, dblk, &
            & frac, donfg, Retcod)
      IF (Retcod == 0) THEN
         !        calc and put the value in users buffer
         Ibuff(i) = WIbuff(dpos(1), dind(1)) * frac(1)
         !           fraction from next value
         IF (frac(2) > 0.0) Ibuff(i) = Ibuff(i) + WIbuff(dpos(2), dind(2)) * frac(2)
      END IF
      IF (i >= Nval .OR. donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wstgti


SUBROUTINE wstgtr(Wdmsfl, Dsn, Stdat, Ndim, Numn, Basn, Skpn, Nval, Rbuff, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ndim
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER, DIMENSION(Ndim) :: Numn
   INTEGER, DIMENSION(Ndim) :: Basn
   INTEGER, DIMENSION(Ndim) :: Skpn
   REAL, INTENT(INOUT), DIMENSION(Nval) :: Rbuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dblk, donfg, dtype, i, rwflg
   INTEGER, DIMENSION(2) :: dind, dpos
   REAL, DIMENSION(2) :: frac
   EXTERNAL wstwnt
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  get real space time data

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Date of data to get
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  NVAL   - Total number of values to get
   !  RBUFF  - Buffer to put values in
   !  RETCOD - Return code
   !  0 - data retrieved
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   rwflg = 1
   dtype = 2
   i = 0
   dblk = 0
   Loop_1_1: DO
      i = i + 1
      CALL wstwnt(Wdmsfl, Dsn, Stdat, rwflg, dtype, Ndim, Numn, Basn, Skpn, dpos, dind, dblk, &
            & frac, donfg, Retcod)
      IF (Retcod == 0) THEN
         !        calc and put the value in users buffer
         Rbuff(i) = WRbuff(dpos(1), dind(1)) * frac(1)
         !           fraction from next value
         IF (frac(2) > 0.0) Rbuff(i) = Rbuff(i) + WRbuff(dpos(2), dind(2)) * frac(2)
      END IF
      IF (i >= Nval .OR. donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wstgtr


SUBROUTINE wstgtd(Wdmsfl, Dsn, Stdat, Ndim, Numn, Basn, Skpn, Nval, Dbuff, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ndim
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER, DIMENSION(Ndim) :: Numn
   INTEGER, DIMENSION(Ndim) :: Basn
   INTEGER, DIMENSION(Ndim) :: Skpn
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Nval) :: Dbuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dblk, donfg, dtype, i, rwflg
   INTEGER, DIMENSION(2) :: dind, dpos
   REAL(KIND=REAL64) :: dtmp
   REAL, DIMENSION(2) :: frac, rtmp
   EXTERNAL wstwnt
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  get double precision space time data

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Date of data to get
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  NVAL   - Total number of values to get
   !  DBUFF  - Buffer to put values in
   !  RETCOD - Return code
   !  0 - data retrieved
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(dtmp, rtmp)

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   rwflg = 1
   dtype = 3
   i = 0
   dblk = 0
   Loop_1_1: DO
      i = i + 1
      CALL wstwnt(Wdmsfl, Dsn, Stdat, rwflg, dtype, Ndim, Numn, Basn, Skpn, dpos, dind, dblk, &
            & frac, donfg, Retcod)
      IF (Retcod == 0) THEN
         !        get the data
         rtmp(1) = WRbuff(dpos(1), dind(1))
         rtmp(2) = WRbuff(dpos(1) + 1, dind(1))
         Dbuff(i) = dtmp * frac(1)
         IF (frac(2) > 0.0) THEN
            !           use part of next value
            rtmp(1) = WRbuff(dpos(2), dind(2))
            rtmp(2) = WRbuff(dpos(2) + 1, dind(2))
            Dbuff(i) = Dbuff(i) + dtmp * frac(2)
         END IF
      END IF
      IF (i >= Nval .OR. donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wstgtd


SUBROUTINE wstpti(Wdmsfl, Dsn, Stdat, Ndim, Numn, Basn, Skpn, Nval, Ibuff, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ndim
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER, DIMENSION(Ndim) :: Numn
   INTEGER, DIMENSION(Ndim) :: Basn
   INTEGER, DIMENSION(Ndim) :: Skpn
   INTEGER, INTENT(IN), DIMENSION(Nval) :: Ibuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dblk, donfg, dtype, i, rwflg
   INTEGER, DIMENSION(2) :: dind, dpos
   REAL, DIMENSION(2) :: frac
   EXTERNAL wdmodt, wdrcup, wstwnt
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  put integer space time data

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Date of data to get
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  NVAL   - Total number of values to get
   !  IBUFF  - Buffer to write values from
   !  RETCOD - Return code
   !  0 - data written
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   rwflg = 2
   dtype = 1
   i = 0
   dblk = 0
   Loop_1_1: DO
      i = i + 1
      CALL wstwnt(Wdmsfl, Dsn, Stdat, rwflg, dtype, Ndim, Numn, Basn, Skpn, dpos, dind, dblk, &
            & frac, donfg, Retcod)
      !         put the value in the buffer
      IF (Retcod == 0) WIbuff(dpos(1), dind(1)) = Ibuff(i)
      IF (i >= Nval .OR. donfg/=0) THEN

         IF (Retcod == 0) THEN
            !           update last record
            CALL wdrcup(Wdmsfl, dind(1))
            !           set dataset modification date attribute
            CALL wdmodt(Wdmsfl, Dsn)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wstpti


SUBROUTINE wstptr(Wdmsfl, Dsn, Stdat, Ndim, Numn, Basn, Skpn, Nval, Rbuff, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ndim
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER, DIMENSION(Ndim) :: Numn
   INTEGER, DIMENSION(Ndim) :: Basn
   INTEGER, DIMENSION(Ndim) :: Skpn
   REAL, INTENT(IN), DIMENSION(Nval) :: Rbuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dblk, donfg, dtype, i, rwflg
   INTEGER, DIMENSION(2) :: dind, dpos
   REAL, DIMENSION(2) :: frac
   EXTERNAL wdmodt, wdrcup, wstwnt
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  put real space time data

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Date of data to get
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  NVAL   - Total number of values to get
   !  RBUFF  - Buffer to write values from
   !  RETCOD - Return code
   !  0 - data written
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   rwflg = 2
   dtype = 2
   i = 0
   dblk = 0
   Loop_1_1: DO
      i = i + 1
      CALL wstwnt(Wdmsfl, Dsn, Stdat, rwflg, dtype, Ndim, Numn, Basn, Skpn, dpos, dind, dblk, &
            & frac, donfg, Retcod)
      !         put the value in the buffer
      IF (Retcod == 0) WRbuff(dpos(1), dind(1)) = Rbuff(i)
      IF (i >= Nval .OR. donfg/=0) THEN

         IF (Retcod == 0) THEN
            !           update last record
            CALL wdrcup(Wdmsfl, dind(1))
            !           set dataset modification date attribute
            CALL wdmodt(Wdmsfl, Dsn)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wstptr


SUBROUTINE wstptd(Wdmsfl, Dsn, Stdat, Ndim, Numn, Basn, Skpn, Nval, Dbuff, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ndim
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER, DIMENSION(Ndim) :: Numn
   INTEGER, DIMENSION(Ndim) :: Basn
   INTEGER, DIMENSION(Ndim) :: Skpn
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Nval) :: Dbuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dblk, donfg, dtype, i, rwflg
   INTEGER, DIMENSION(2) :: dind, dpos
   REAL(KIND=REAL64) :: dtmp
   REAL, DIMENSION(2) :: frac, rtmp
   EXTERNAL wdmodt, wdrcup, wstwnt
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  put double precision space time data

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Data-set number
   !  STDAT  - Date of data to get
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  NVAL   - Total number of values to get
   !  DBUFF  - Buffer to write values from
   !  RETCOD - Return code
   !  0 - data written
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(dtmp, rtmp)

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   rwflg = 2
   dtype = 3
   i = 0
   dblk = 0
   Loop_1_1: DO
      i = i + 1
      CALL wstwnt(Wdmsfl, Dsn, Stdat, rwflg, dtype, Ndim, Numn, Basn, Skpn, dpos, dind, dblk, &
            & frac, donfg, Retcod)
      IF (Retcod == 0) THEN
         !        put the data into the wdm buffer
         dtmp = Dbuff(i)
         WRbuff(dpos(1), dind(1)) = rtmp(1)
         WRbuff(dpos(1) + 1, dind(1)) = rtmp(2)
      END IF
      IF (i >= Nval .OR. donfg/=0) THEN

         IF (Retcod == 0) THEN
            !           update last record
            CALL wdrcup(Wdmsfl, dind(1))
            !           set dataset modification date attribute
            CALL wdmodt(Wdmsfl, Dsn)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wstptd


SUBROUTINE wstscp(Dirfg, Wdmsfl, Stdsn, Ntmdsn, Tmdsn, Stdat, Tunit, Tstep, Nov, Qualfg, Ndim, &
      & Numn, Basn, Skpn, Bufmax, Sbuff, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ntmdsn
   INTEGER :: Ndim
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Dirfg
   INTEGER :: Wdmsfl
   INTEGER :: Stdsn
   INTEGER, DIMENSION(Ntmdsn) :: Tmdsn
   INTEGER, DIMENSION(6) :: Stdat
   INTEGER :: Tunit
   INTEGER :: Tstep
   INTEGER, INTENT(IN) :: Nov
   INTEGER :: Qualfg
   INTEGER, DIMENSION(Ndim) :: Numn
   INTEGER, DIMENSION(Ndim) :: Basn
   INTEGER, DIMENSION(Ndim) :: Skpn
   REAL, INTENT(INOUT), DIMENSION(Bufmax) :: Sbuff
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: bcnt, cbuf, cdsn, cnov, ctst, i, i0, i1, lnov, redo, stdim, tnov
   INTEGER, DIMENSION(6) :: bufdat, nxtdat, tmpdat
   EXTERNAL timadd, wdatcp, wdtget, wdtput, wstgtr, wstptr, wtddel
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  copy from WDM space time data set to timeseries data sets or
   !  from WDM timseries data sets to space time data set

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DIRFG  - Direction to copy flag - 1 st to ts, 2 ts to st
   !  WDMSFL - Fortran unit number of WDM file
   !  STDSN  - Space time data-set number
   !  NTMDSN - Number of timeseries data-sets
   !  TMDSN  - Timeseries data-set numbers
   !  STDAT  - Starting date of data to copy
   !  TUNIT  - Time units to get
   !  TSTEP  - Time step to get
   !  NOV    - Number of values to get
   !  QUALFG - Timeseries quality of data flag
   !  NDIM   - Number of dimensions specified
   !  NUMN   - Number of values to get in each dimension
   !  BASN   - Base value in each dimension
   !  SKPN   - Skip value in each dimension
   !  BUFMAX - Size of buffer for intermediate storage
   !  SBUFF  - Buffer for intermediate storage
   !  RETCOD - Return code
   !  0 - data copied
   !  -8 - invalid date
   !  -9 - data not present in current group
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -14 - date specified not within valid range for data set
   !  -15 - VBTIME=1 and DELT,TUNITS do not agree
   !  with the data set
   !  -20 - problem with one or more of following:
   !  GPFLG, DXX, NVAL, QUALVL, LTSTEP, LTUNIT
   !  -21 - date from WDM doesn't match expected date
   !  -36 - missing needed following data for a get
   !  -37 - no data present
   !  -38 - missing part of time required
   !  -39 - missing data group
   !  -40 - no data available
   !  -41 - no data to read
   !  -42 - overlap an existing group
   !  -44 - trying to get/put more data than in block
   !  -45 - types don't match
   !  -47 - bad direction flag
   !  -48 - conflicting specification of space time dimensions and
   !  number of timeseries data sets
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + LOCAL VARIABLES + + +

   !  + + + INTRINSICS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   i0 = 0
   i1 = 1

   IF (Dirfg < 1 .OR. Dirfg > 2) THEN
      !     bad direction flag
      Retcod = -47
   ELSE
      !     how much space time data is specified
      stdim = 1
      DO i = 1, Ndim
         stdim = stdim * Numn(i)
      END DO
      IF (stdim/=Ntmdsn) THEN
         !        conflicting specification of space time dimensions and
         !        number of timeseries data sets
         Retcod = -48
      ELSE
         !        is the buffer big enough to store all data
         tnov = (Bufmax - Ntmdsn) / Ntmdsn
         IF (tnov >= Nov) THEN
            !           buffer plenty big
            bcnt = 1
            lnov = Nov
         ELSE
            !           need multiple buffers
            bcnt = Nov / tnov
            lnov = mod(Nov, tnov)
            IF (lnov/=0) THEN
               !              need a final buffer
               bcnt = bcnt + 1
            ELSE
               !              end on a buffer boundary
               lnov = tnov
            END IF
         END IF

         !        make copy of starting date
         CALL wdatcp(Stdat, tmpdat)
         !        initialize buffer parms
         cnov = tnov
         cbuf = 1
         !        save start date of buffer
         20 CALL wdatcp(tmpdat, bufdat)
         !        loop to process a buffer of data
         !             final buffer
         IF (cbuf == bcnt) cnov = lnov
         IF (Dirfg == 1) THEN
            !           space time to timeseries
            ctst = 1
            Loop_1_2: DO
               !              get space time data
               CALL wstgtr(Wdmsfl, Stdsn, tmpdat, Ndim, Numn, Basn, Skpn, Ntmdsn, Sbuff, Retcod)
               IF (Retcod == 0) THEN
                  !                 put in buffer positions for timeseries
                  DO cdsn = 1, Ntmdsn
                     i = Ntmdsn + (cdsn - 1) * cnov + ctst
                     Sbuff(i) = Sbuff(cdsn)
                  END DO
               END IF
               CALL timadd(tmpdat, Tunit, Tstep, i1, nxtdat)
               CALL wdatcp(nxtdat, tmpdat)
               ctst = ctst + 1
               IF (ctst > cnov .OR. Retcod/=0) THEN
                  IF (Retcod == 0) THEN
                     !                    write timeseries data sets
                     cdsn = 1
                     Loop_2_1: DO
                        redo = 0
                        i = Ntmdsn + (cdsn - 1) * cnov + 1
                        CALL wdtput(Wdmsfl, Tmdsn(cdsn), Tstep, bufdat, cnov, i0, Qualfg, Tunit, &
                              & Sbuff(i), Retcod)
                        IF (Retcod == -9) THEN
                           !                          couldn't overwrite data, delete existing data
                           CALL wtddel(Wdmsfl, Tmdsn(cdsn), bufdat, i1, Retcod)
                           !                       try again
                           IF (Retcod == 0) redo = 1
                        END IF
                        IF (redo/=1) THEN
                           cdsn = cdsn + 1
                           IF (Retcod/=0 .OR. cdsn > Ntmdsn) EXIT Loop_2_1
                        END IF
                     END DO Loop_2_1
                  END IF
                  EXIT Loop_1_2
               END IF
            END DO Loop_1_2
         ELSE
            !           timeseries to space time, get timeseries data
            cdsn = 1
            Loop_1_4: DO
               i = Ntmdsn + (cdsn - 1) * cnov + 1
               CALL wdtget(Wdmsfl, Tmdsn(cdsn), Tstep, bufdat, cnov, i1, Qualfg, Tunit, Sbuff(i), &
                     & Retcod)
               cdsn = cdsn + 1
               IF (Retcod/=0 .OR. cdsn > Ntmdsn) THEN
                  IF (Retcod == 0) THEN
                     !                    put space time data for each timestep
                     ctst = 1
                     Loop_2_3: DO
                        !                       put in buffer positions for space time
                        DO cdsn = 1, Ntmdsn
                           i = Ntmdsn + (cdsn - 1) * cnov + ctst
                           Sbuff(cdsn) = Sbuff(i)
                        END DO
                        !                       put space time data
                        CALL wstptr(Wdmsfl, Stdsn, tmpdat, Ndim, Numn, Basn, Skpn, Ntmdsn, Sbuff, &
                              & Retcod)
                        !                       calc next timestep
                        CALL timadd(tmpdat, Tunit, Tstep, i1, nxtdat)
                        CALL wdatcp(nxtdat, tmpdat)
                        ctst = ctst + 1
                        IF (ctst > cnov .OR. Retcod/=0) EXIT Loop_2_3
                     END DO Loop_2_3
                  END IF
                  EXIT Loop_1_4
               END IF
            END DO Loop_1_4
         END IF
         cbuf = cbuf + 1
         IF (cbuf <= bcnt .AND. Retcod == 0) GOTO 20
      END IF
   END IF

END SUBROUTINE wstscp
