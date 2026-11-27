!

SUBROUTINE prwmla(Messfl, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER :: cnum, copyfg, dsnfrc, errflg, i, i0, i1, inum, iret, ndsn, ntype, nwdmfl, odsn, &
         & retcod, sclu, sgrp
   INTEGER, DIMENSION(3) :: cval
   INTEGER, DIMENSION(2) :: ival
   REAL, DIMENSION(1) :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff
   EXTERNAL pmxtxi, prwlad, qrespm, wddsck, wddscl, zgtret, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Add a dataset label and attributes to the WDMSFL,
   !     may be a copy of an existing dataset label and attributes

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file

   !     + + + LOCAL VARIABLES + + +
   !     CHARACTER*10 WNDNAM

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   sclu = 27

   !     allow previous command
   i = 4
   CALL zstcma(i, i1)
   Loop_1_1: DO

      errflg = 0
      inum = 2
      CALL zipi(inum, i0, ival)
      cnum = 1
      CALL zipi(3 * cnum, i1, cval)
      sgrp = 1
      !       ask if the new dataset is like any others
      CALL qrespm(Messfl, sclu, sgrp, inum, i1, cnum, ival, rval, cval, tbuff)
      !       get user exit command value
      CALL zgtret(iret)

      IF (iret == 1) THEN
         !         user wants to continue
         copyfg = cval(1)
         ndsn = ival(1)
         odsn = ival(2)
         !         check existance
         CALL wddsck(Wdmsfl, ndsn, dsnfrc, retcod)
         IF (retcod == 0) THEN
            !           error, dataset already exists
            sgrp = 2
            CALL pmxtxi(Messfl, sclu, sgrp, i1, i1, i0, i1, ndsn)
            errflg = 1
         END IF
         IF (copyfg == 1 .AND. errflg == 0) THEN
            !           copying from existing data set
            !           try to copy the attributes
            !           assume same wdm file and data set type
            nwdmfl = Wdmsfl
            ntype = 0
            CALL wddscl(Wdmsfl, odsn, nwdmfl, ndsn, ntype, retcod)
            IF (retcod == -61) THEN
               !             old dataset doesnt exist
               sgrp = 3
               CALL pmxtxi(Messfl, sclu, sgrp, i1, i1, i0, i1, odsn)
               errflg = 1
            END IF
         ELSE IF (errflg == 0) THEN
            !           dataset attributes to be entered by user
            CALL prwlad(Messfl, Wdmsfl, sclu, ndsn, errflg)
         END IF
      ELSE
         !         user wants outta here
         errflg = -1
      END IF
      IF (errflg <= 0) THEN

         !     turn off previous command
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !PRH      IF (ERRFLG.EQ.0) THEN
   !PRHC       ask if modifications are required
   !PRH        SGRP= 4
   !PRH        CALL QRESP (MESSFL,SCLU,SGRP,MODFLG)
   !PRH        MODFLG= MODFLG- 1
   !PRHC       user want to modify
   !PRH        I= 1
   !PRH        WNDNAM= 'Build (DB)'
   !PRH        CALL PRWMLM (MESSFL,WDMSFL,I,NDSN,WNDNAM)
   !PRH      END IF

END SUBROUTINE prwmla


SUBROUTINE prwlad(Messfl, Wdmsfl, Sclu, Dsn, Errflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Errflg
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3) :: cval
   INTEGER :: dstype, i, i1, inum, iret, ndn, ndp, nsa, nsasp, nup, prmind, psa, sgrp, tcode, &
         & tsstep, usrlev
   INTEGER, DIMENSION(5) :: ival
   REAL, DIMENSION(1) :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff
   EXTERNAL anprgt, atradq, prntxi, qresp, qrespm, wdlbax, zgtret
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     ask a user for information relating to adding a new
   !     dataset attributes, add the attributes, but no data

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - Cluster containing information for this subroutine
   !     DSN    - dataset number to be added
   !     ERRFLG - Error flag, -1 user wants outta here, 0 ok

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(ival(1), ndn), (ival(2), nup), (ival(3), nsa), (ival(4), nsasp), &
         & (ival(5), ndp)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   !     get users experience level (0-lots, 1-some, 2-none)
   prmind = 45
   CALL anprgt(prmind, usrlev)

   100 Errflg = 0
   !       prompt user for dsn type
   sgrp = 11
   CALL qresp(Messfl, Sclu, sgrp, dstype)
   !       get user exit command value
   CALL zgtret(iret)
   IF (iret == 1) THEN
      !         user wants to keep going, default attributes space allocation
      ndn = 10
      nup = 20
      nsa = 20
      nsasp = 50
      IF (dstype == 1) THEN
         !           timeseries
         ndp = 100
      ELSE
         !           other dataset types need lots of data pointer space
         ndp = 200
      END IF

      IF (usrlev == 0) THEN
         Loop_1_1: DO
            !             lots of experience, user may specify label space allocation
            inum = 5
            sgrp = 12
            CALL qrespm(Messfl, Sclu, sgrp, inum, i1, i1, ival, rval, cval, tbuff)
            !             return code
            CALL zgtret(iret)
            IF (iret == 1) THEN
               !               is their enough space?
               i = ndn + nup + (nsa * 2) + nsasp + ndp + 20
               IF (i > 508) THEN
                  Errflg = 1
                  sgrp = 13
                  CALL prntxi(Messfl, Sclu, sgrp, i)
               END IF
            ELSE IF (iret == 2) THEN
               !               user wants prev
               Errflg = -1
            END IF
            IF (Errflg/=1) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   ELSE
      !         user wants out
      Errflg = -2
   END IF
   IF (Errflg == -1) GOTO 100

   IF (Errflg == 0) THEN
      !       add the general part of the attributes
      CALL wdlbax(Wdmsfl, Dsn, dstype, ndn, nup, nsa, nsasp, ndp, psa)

      IF (dstype == 1) THEN
         !         add timeseries attributes
         tsstep = 1
         tcode = 5
         CALL atradq(Messfl, Wdmsfl, Sclu, Dsn, tsstep, tcode, iret)
      END IF

      !       add attributes
      !PRH        CALL PRWLAS (MESSFL,WDMSFL,SCLU,DSN,DSTYPE)
   END IF

END SUBROUTINE prwlad


SUBROUTINE atradq(Messfl, Wdmsfl, Sclu, Dsn, Tsstep, Tcode, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(INOUT) :: Tsstep
   INTEGER, INTENT(INOUT) :: Tcode
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(10), SAVE :: attr
   INTEGER, SAVE :: badi, len1, len5, len80, otflg
   CHARACTER(1), SAVE :: blnk
   INTEGER :: cnum, i, i0, i1, inum, ipt, len, lenret, sgrp, sta
   INTEGER, EXTERNAL :: crinte, lenstr
   INTEGER, DIMENSION(7, 3) :: cval
   INTEGER, DIMENSION(3), SAVE :: iptn, lena
   INTEGER, DIMENSION(2) :: ival
   INTEGER, DIMENSION(12) :: ret
   REAL, DIMENSION(1) :: rval
   INTEGER, DIMENSION(5), SAVE :: store
   CHARACTER(1), DIMENSION(80) :: tbuff
   CHARACTER(18) :: wndnam
   EXTERNAL cktstu, copyi, prntxt, qrespm, wdbsac, wdbsai, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds some of the required attributes to a new
   !     dataset.  General specification attributes added are TSTYPE,
   !     STCODE, STAID, and STANAM.  Time specification attributes are
   !     TSSTEP, TCODE, TGROUP, TSBYR, TSFORM, and VBTIME.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     WDMSFL - Fortran unit number of message file
   !     SCLU   - Cluster containing information for this subroutine
   !     DSN    - number of new dataset
   !     TSSTEP - time step in TCODE units
   !     TCODE  - time units
   !              1 - second   4 - day
   !              2 - minute   5 - month
   !              3 - hour     6 - year
   !     RETC   - return code, the sum of the absolute values of
   !              the returns for each of the attributes added, a
   !              0 indicates no errors

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA otflg, len1, len5, badi/1, 1, 5, -999/
   DATA blnk, len80/" ", 80/

   !                 TS-  STA STA T-   T-    TS-  VB-  CO-  TS-  TS-
   !                 TYPE  ID NAM CODE GROUP FORM TIME MPFG STEP BYR
   DATA attr/1, 2, 45, 17, 34, 84, 85, 83, 33, 27/
   DATA iptn/1, 5, 21/
   DATA lena/4, 16, 48/
   DATA store/4, 4, 1, 1, 1/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   lenret = 12
   CALL zipi(lenret, i0, ret)

   !     get general description attributes
   CALL zipc(len80, blnk, tbuff)
   cnum = 3
   sgrp = 21
   CALL qrespm(Messfl, Sclu, sgrp, i1, i1, cnum, ival, rval, cval, tbuff)

   !     add attributes to dataset
   DO i = 1, 3
      ipt = iptn(i)
      len = lenstr(lena(i), tbuff(ipt))
      IF (i == 2 .AND. len > 0) THEN
         !         special case for station id
         sta = crinte(badi, len, tbuff(ipt))
         IF (sta/=badi .AND. len < 10) THEN
            !           integer station id
            CALL wdbsai(Wdmsfl, Dsn, Messfl, 51, 1, sta, ret(i + 1))
            len = 0
         END IF
      END IF
      !         character attributes
      IF (len > 0) CALL wdbsac(Wdmsfl, Dsn, Messfl, attr(i), lena(i), tbuff(ipt), ret(i + 1))
   END DO

   IF (Tsstep > 0 .AND. Tsstep < 1441) THEN
      !       already defined timesetp
      ival(1) = Tsstep
   ELSE
      !       unknown timestep
      ival(1) = -999
   END IF
   ival(2) = -999
   CALL copyi(len5, store, cval(1, 1))
   IF (Tcode > 0 .AND. Tcode < 7) THEN
      cval(1, 1) = Tcode
      IF (Tcode == 6) cval(2, 1) = 7 - 2
   END IF
   Loop_1_1: DO

      !       get time specification attributes
      Retc = 0
      inum = 2
      cnum = 5
      sgrp = 22
      CALL qrespm(Messfl, Sclu, sgrp, inum, i1, cnum, ival, rval, cval, tbuff)
      !       check that time step and time units are compatible
      wndnam = "Build (DB) Problem"
      CALL cktstu(ival(1), cval(1, 1), otflg, wndnam, Retc)
      IF (Retc == 0 .AND. cval(1, 1) >= cval(2, 1) + 2) THEN
         !         group pointer not compatible with time units
         Retc = 1
         sgrp = 23
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      IF (Retc == 0) THEN

         !     add attributes to dataset
         cval(2, 1) = cval(2, 1) + 2
         cval(6, 1) = ival(1)
         cval(7, 1) = ival(2)
         DO i = 4, 10
            CALL wdbsai(Wdmsfl, Dsn, Messfl, attr(i), len1, cval(i - 3, 1), ret(i + 1))
         END DO

         Tsstep = ival(1)
         Tcode = cval(1, 1)

         !     check return codes for attributes added
         Retc = 0
         DO i = 2, lenret
            Retc = Retc + abs(ret(i))
         END DO
         !       error in adding attribute(s)
         IF (Retc/=0) ret(1) = Retc
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE atradq


SUBROUTINE prwlas(Messfl, Wdmsfl, Sclu, Dsn, Dstype)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Dstype
   !
   ! Local variable declarations
   !
   INTEGER :: donfg, dptr, errflg, i, match, reqfg, retc, rind, rrec, saind, salen, sarqwd, satyp, &
         & sgrp
   CHARACTER(1), DIMENSION(6) :: sanam
   INTEGER, DIMENSION(12) :: sareq
   INTEGER, EXTERNAL :: wdrcgo, wdsasv
   CHARACTER(10) :: wndnam
   EXTERNAL prntxt, wadnsa, wattus, wddsck, wdrcup, wdsaam, wdsagn, wdsagy
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     adds search attributes to a new dataset

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - Cluster containing information for this subroutine
   !     DSN    - dataset number on WDM file
   !     DSTYPE - type of dataset, 1- timeseries, etc.

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   errflg = 0
   reqfg = 1
   saind = 0
   Loop_1_2: DO

      !     loop to add attributes
      IF (reqfg > 0) THEN
         !         required loop
         match = 0
         Loop_2_1: DO
            saind = saind + 1
            !           be sure attributes record stays in the buffer
            CALL wddsck(Wdmsfl, Dsn, rrec, retc)
            rind = wdrcgo(Wdmsfl, rrec)
            IF (saind == 1) THEN
               !             first time through, set flag for call to WADNSA
               i = 1
               !             may need to update record for previously added attributes
               CALL wdrcup(Wdmsfl, rind)
               !             force get of first available attribute
               saind = 0
            ELSE
               i = 0
            END IF
            !           get the next available attribute's index from message file
            CALL wadnsa(Messfl, i, saind)
            IF (i == 1) THEN
               !             be sure attributes record didnt get kicked out of buffer
               !             due to shuffling of attribute datasets in 1st call to WADNSA
               CALL wddsck(Wdmsfl, Dsn, rrec, retc)
               rind = wdrcgo(Wdmsfl, rrec)
            END IF
            IF (saind > 0) THEN
               !             valid index, get info from message file
               CALL wdsagy(Messfl, saind, sanam, dptr, satyp, salen, sarqwd, i)
               CALL wattus(sarqwd, sareq)
               i = sareq(Dstype)
            END IF
            IF (i == 2 .OR. saind <= 0) THEN
               IF (saind == 0) THEN
                  reqfg = 0
                  !           may need to update attributes record
                  CALL wdrcup(Wdmsfl, rind)
               ELSE
                  !           is attribute already present?
                  match = wdsasv(saind, WIbuff(1, rind))
                  IF (match == 0 .AND. reqfg == 1) THEN
                     !             will be prompted for required attributes
                     sgrp = 30
                     CALL prntxt(Messfl, Sclu, sgrp)
                     reqfg = 2
                  END IF
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
      IF (reqfg == 0) THEN
         !         optional loop, ask which attribute
         CALL wdsagn(Messfl, saind, sanam, donfg)
         !         be sure attributes record didnt get kicked out of buffer
         CALL wddsck(Wdmsfl, Dsn, rrec, retc)
         rind = wdrcgo(Wdmsfl, rrec)
         IF (donfg == 0) THEN
            !           not done, check to see if already present
            match = wdsasv(saind, WIbuff(1, rind))
         ELSE
            !           done, force exit
            match = 1
            errflg = 1
         END IF
      END IF

      IF (match == 0) THEN
         !         looking to add this attribute
         IF (reqfg == 0) THEN
            !           still need to get attribute info
            CALL wdsagy(Messfl, saind, sanam, dptr, satyp, salen, sarqwd, i)
            CALL wattus(sarqwd, sareq)
            i = sareq(Dstype)
         END IF
         IF (i == 2 .OR. (reqfg == 0 .AND. i > 0)) THEN
            !           add this attribute
            wndnam = "Build (DB)"
            CALL wdsaam(Messfl, saind, sanam, satyp, salen, dptr, wndnam, WIbuff(1, rind), &
                  & WRbuff(1, rind), errflg)
         ELSE IF (reqfg == 0) THEN
            !           attribute not allowed for this type
            sgrp = 31
            CALL prntxt(Messfl, Sclu, sgrp)
         END IF
      ELSE IF (errflg == 0 .AND. reqfg == 0) THEN
         !         attribute present already
         sgrp = 32
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      IF (errflg/=0) THEN

         !     update new attributes
         CALL wdrcup(Wdmsfl, rind)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE prwlas
