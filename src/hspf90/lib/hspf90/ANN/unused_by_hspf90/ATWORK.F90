!

SUBROUTINE prwmsl(Messfl, Wdmsfl, Maxdsn, Dsn, Dsncnt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   !
   ! Local variable declarations
   !
   INTEGER :: opt, sclu, sgrp
   CHARACTER(8) :: pthnam
   CHARACTER(13) :: wndnam
   EXTERNAL prntxt, prwmad, prwmlm, prwmlv, prwmse, qresp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     work interactively with WDM file attributes

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     MAXDSN - maximum size of DSN array
   !     DSN    - array of dataset numbers
   !     DSNCNT - count of datasets to work with

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     set message file group
   sclu = 22

   !       opt: 1-select,2-add,3-modify,4-delete,5-view,6-return
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, opt)

   IF (opt > 1 .AND. opt <= 4 .AND. Dsncnt == 0) THEN
      !         can't do option, no data sets selected
      !myg      ** remove '+ 1' fr. line below when Add added as separate option
      sgrp = opt + 1
      CALL prntxt(Messfl, sclu, sgrp)
   ELSE
      !         ok to do option
      !myg      ** add in 200 to GOTO below when Add option made separate
      SELECT CASE (opt)
      CASE (1)
      CASE (2)

         !           modify old attributes
         wndnam = "Modify (DAM)"
         CALL prwmlm(Messfl, Wdmsfl, sclu, Dsncnt, Dsn, wndnam)
         GOTO 200
      CASE (3)

         !           delete attributes
         CALL prwmad(Messfl, Wdmsfl, sclu, Dsncnt, Dsn)
         GOTO 200
      CASE (4)

         !           view dataset attributes
         CALL prwmlv(Messfl, Wdmsfl, Maxdsn, Dsncnt, Dsn)

         !           return to Data
         GOTO 200
      CASE (5)
         GOTO 200
      END SELECT

      !           select data sets
      pthnam = "DA      "

      !           add attributes
      !myg        ** needs to be added in--we want Add to be a separate menu
      !myg           option and not be combined w/ Modify **
      CALL prwmse(Messfl, Wdmsfl, Maxdsn, pthnam, Dsn, Dsncnt)

   END IF

   200 IF (opt/=5) GOTO 100

END SUBROUTINE prwmsl


SUBROUTINE prwmlm(Messfl, Wdmsfl, Sclu, Dsncnt, Dsn, Wndnam)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsn
   CHARACTER(*), INTENT(IN) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER :: dind, donfg, dptr, drec, dstype, errflg, i, iret, j, l, retc, saind, salen, sarqwd, &
         & satyp, saupfg, sgrp
   CHARACTER(1), DIMENSION(6) :: sanam
   INTEGER, DIMENSION(12) :: sareq
   CHARACTER(20) :: tmpnam
   INTEGER, EXTERNAL :: wddtfg, wdrcgo
   EXTERNAL pmxtxi, prntxi, wattus, wddsck, wdrcup, wdsaam, wdsagn, wdsagy, zgtret, zmnsst, &
         & zstcma, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Add or modify attributes on WDM file data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - cluster number on message file
   !     DSNCNT - count of attributes to modify
   !     DSN    - array of DSNCNT dataset numbers
   !     WNDNAM - data screen window name

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i = 4
   j = 1
   !     allow 'Prev' command
   CALL zstcma(i, j)
   i = 16
   !     allow 'Intrpt' command
   CALL zstcma(i, j)

   !       which attribute?
   100 CALL zwnset(Wndnam)
   CALL wdsagn(Messfl, saind, sanam, donfg)
   !       get user exit command value
   CALL zgtret(iret)
   IF (donfg == 0 .AND. iret == 1) THEN
      !         update the specified attribute
      CALL wdsagy(Messfl, saind, sanam, dptr, satyp, salen, sarqwd, saupfg)
      CALL wattus(sarqwd, sareq)
      i = 1
      Loop_1_1: DO
         !           get the attributes part of dataset
         CALL wddsck(Wdmsfl, Dsn(i), drec, retc)
         dind = wdrcgo(Wdmsfl, drec)
         dstype = WIbuff(6, dind)
         IF (sareq(dstype) == 0) THEN
            !             attribute is not allowed for this dataset
            l = len(Wndnam)
            tmpnam = Wndnam(1:l) // " Problem"
            CALL zwnset(tmpnam)
            sgrp = 10
            CALL prntxi(Messfl, Sclu, sgrp, Dsn(i))
         ELSE IF (saupfg == 1 .AND. wddtfg(drec, WIbuff(1, dind)) == 1) THEN
            !             cant update this attribute if data is present
            l = len(Wndnam)
            tmpnam = Wndnam(1:l) // " Problem"
            CALL zwnset(tmpnam)
            sgrp = 11
            CALL prntxi(Messfl, Sclu, sgrp, Dsn(i))
         ELSE
            !             attribute is allowed
            CALL zwnset(Wndnam)
            sgrp = 12
            j = 1
            CALL pmxtxi(Messfl, Sclu, sgrp, j, j, -j, j, Dsn(i))
            !             save message
            CALL zmnsst
            CALL wdsaam(Messfl, saind, sanam, satyp, salen, dptr, Wndnam, WIbuff(1, dind), &
                  & WRbuff(1, dind), errflg)
            !             write modified attributes
            CALL wdrcup(Wdmsfl, dind)
         END IF
         !           get user exit command values
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !             user wants next data set
            i = i + 1
         ELSE IF (iret == 2) THEN
            !             user wants previous data set
            i = i - 1
         ELSE IF (iret == 7) THEN
            !             user wants to interrupt modifications
            i = Dsncnt + 1
         END IF
         IF (i <= 0 .OR. i > Dsncnt) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (donfg == 0) GOTO 100

   i = 4
   j = 0
   !     turn off 'Prev' command
   CALL zstcma(i, j)
   i = 16
   !     turn off 'Intrpt' command
   CALL zstcma(i, j)

END SUBROUTINE prwmlm


SUBROUTINE prwmad(Messfl, Wdmsfl, Sclu, Dsncnt, Dsn)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsn
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: clen, donfg, i, i0, i1, init, onum, retcod, saind, salen, sarqwd, satyp, saupfg, &
         & sgrp
   REAL(KIND=REAL64) :: dval
   INTEGER, DIMENSION(2) :: otyp
   REAL :: rval
   CHARACTER(1), DIMENSION(6) :: sanam
   EXTERNAL pmxtxm, wdbsad, wdsagn, wdsagy, zbldwr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine to delete attributes

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - Cluster containing messages for this routine
   !     DSNCNT - count of attributes to modify
   !     DSN    - array of DSNCNT dataset numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   blnk = " "
   clen = 6
   onum = 2
   otyp(1) = 4
   otyp(2) = 1
   Loop_1_1: DO

      !       specify attribute to delete
      CALL wdsagn(Messfl, saind, sanam, donfg)

      IF (donfg == 0) THEN
         !         attribute specified, get info about it
         CALL wdsagy(Messfl, saind, sanam, i, satyp, salen, sarqwd, saupfg)
         init = 1
         DO i = 1, Dsncnt
            !           try to delete specified attribute for each data set in buffer
            CALL wdbsad(Wdmsfl, Dsn(i), saind, saupfg, sarqwd, salen, retcod)
            IF (retcod == 0) THEN
               !             successful delete
               sgrp = 14
            ELSE IF (retcod == -81) THEN
               !             dataset doesn't exist
               sgrp = 15
            ELSE IF (retcod == -107) THEN
               !             attribute not present
               sgrp = 16
            ELSE IF (retcod == -104) THEN
               !             data present, cant delete
               sgrp = 17
            ELSE IF (retcod == -106) THEN
               !             attribute required, cant delete
               sgrp = 18
            END IF
            CALL pmxtxm(Messfl, Sclu, sgrp, i1, init, onum, otyp, i1, Dsn(i), rval, dval, clen, &
                  & sanam)
            init = -1
         END DO
         !         hold screen
         CALL zbldwr(i0, blnk, i0, i0, i)
      END IF
      IF (donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE prwmad


SUBROUTINE wdsaam(Messfl, Saind, Sanam, Satyp, Salen, Dptr, Wndnam, Tibuff, Trbuff, Errflg)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXFLD.INC'
   INCLUDE 'CSCREN.INC'
   INCLUDE 'ZCNTRL.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MLEN = 300
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Saind
   CHARACTER(1), INTENT(IN), DIMENSION(6) :: Sanam
   INTEGER, INTENT(IN) :: Satyp
   INTEGER, INTENT(IN) :: Salen
   INTEGER, INTENT(IN) :: Dptr
   CHARACTER(*), INTENT(IN) :: Wndnam
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(512) :: Tibuff
   REAL, INTENT(INOUT), DIMENSION(512) :: Trbuff
   INTEGER, INTENT(OUT) :: Errflg
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(6), SAVE :: center
   REAL, EXTERNAL :: chrdec
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: chrint, wdptcl, wmspiv
   INTEGER :: clen, dpos, drec, i, iret, j, k, l, lsalen, psaval, retcod, tlen
   CHARACTER(1), DIMENSION(4), SAVE :: cnone
   REAL(KIND=REAL64) :: dval
   INTEGER, SAVE :: i0, i1, i10, i6, i78
   EXTERNAL chrchr, chrdel, decchr, dprchr, intchr, wadgdf, wadgds, wadghl, wadgra, wadgva, &
         & wdsasp, zedt0m, zipc, zscini, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     adds an individual search attribute to a dataset

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SAIND  - index number of search attribute
   !     SANAM  - name of search attribute
   !     SATYP  - type of search attribute
   !     SALEN  - length of search attribute
   !     DPTR   - pointer to attribute info on message file
   !     WNDNAM - data screen window name
   !     TIBUFF - buffer containing integer version of dsn label
   !     TRBUFF - buffer containing real version of dsn label
   !     ERRFLG - error return code, 1 if out of room

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i6, i10, i78/0, 1, 6, 10, 78/
   DATA center, cnone/"E", "n", "t", "e", "r", " ", "n", "o", "n", "e"/

   !     + + + END SPECIFICATIONS + + +

   Errflg = 0
   !     get space for new attribute
   CALL wdsasp(Saind, Salen, Satyp, Tibuff, psaval, retcod)

   IF (psaval > 0 .AND. retcod/=-103) THEN
      !       fill in necessary screen parameters
      !       init valid response string
      i = 960
      CALL zipc(i, BLnk, RSpstr)
      !       init screen
      CALL zscini
      !       init help to off
      CALL zstcma(i1, i0)
      GPtr = 0
      !       turn on Oops
      CALL zstcma(8, i1)
      !       turn on limits
      CALL zstcma(6, i1)
      !       number of field
      NFlds = 1
      !       set window name
      ZScnam = Wndnam
      !       build prompt for this attribute
      !       put 'Enter' buffer in prompt
      CALL chrchr(i6, center, ZMntx1(1, 3))
      ZMntx1(13, 3) = ","
      !       put attribute name in prompt
      CALL chrchr(i6, Sanam, ZMntx1(7, 3))
      !       get description
      CALL wadgds(Messfl, Dptr, ZMntx1(15, 3))
      !       make the question look pretty
      DO j = 12, 8, -1
         IF (ZMntx1(j, 3) == BLnk) CALL chrdel(i78, j, ZMntx1(1, 3))
      END DO
      !       length of string
      ZMnlen(3) = 78
      !       assign type
      IF (Satyp == 1) THEN
         FTyp(1) = "I"
      ELSE IF (Satyp == 2) THEN
         FTyp(1) = "R"
      ELSE IF (Satyp == 3) THEN
         FTyp(1) = "C"
      ELSE IF (Satyp == 4) THEN
         FTyp(1) = "D"
      END IF
      APos(1) = 1
      !       get help if available
      CALL wadghl(Messfl, Dptr, tlen, drec, dpos)
      IF (tlen > 0) THEN
         !         save pointer to help
         HPtr(1) = wdptcl(drec, dpos)
      ELSE
         HPtr(1) = 0
      END IF
      !       assign starting line and column
      FLin(1) = 4
      SCol(1) = 1
      !       set number of lines for screen
      ZMnnli = 4
      IF (Satyp == 3) THEN
         !         character, only one value to get
         lsalen = 1
      ELSE
         lsalen = Salen
      END IF
      DO i = 1, lsalen
         Loop_2_1: DO
            !         get required number of values
            !           back to here on an 'Oops'
            IF (Satyp <= 2 .OR. Satyp == 4) THEN
               !             numeric field
               FLen(1) = 10
               !             get min, max, default
               CALL wadgra(Messfl, Dptr, Satyp, RMin(1), RMax(1))
               CALL wadgdf(Messfl, Dptr, Satyp, RDef(1))
               IF (Satyp == 1) THEN
                  IMin(1) = RMin(1)
                  IMax(1) = RMax(1)
                  IDef(1) = RDef(1)
               ELSE IF (Satyp == 4) THEN
                  DMin(1) = RMin(1)
                  DMax(1) = RMax(1)
                  DDef(1) = RDef(1)
               END IF
               IF (retcod == 0) THEN
                  !               adding new value, put 'none' in field to start
                  j = 4
                  CALL chrchr(j, cnone, ZMntx1(1, 4))
               ELSE
                  !               put existing value in field
                  j = psaval + i - 1
                  IF (Satyp == 1) THEN
                     CALL intchr(Tibuff(j), FLen(1), i1, k, ZMntx1(1, 4))
                  ELSE IF (Satyp == 2) THEN
                     CALL decchr(Trbuff(j), FLen(1), i1, k, ZMntx1(1, 4))
                  ELSE IF (Satyp == 4) THEN
                     dval = Trbuff(j)
                     CALL dprchr(dval, FLen(1), i1, k, ZMntx1(1, 4))
                  END IF
               END IF
            ELSE
               !             character field
               IF (Salen <= 76) THEN
                  !               use full attribute length as field length
                  FLen(1) = Salen
               ELSE
                  !               attribute won't fit in field, need to limit field length
                  FLen(1) = 76
               END IF
               !             get valid responses
               CALL wadgva(Messfl, Dptr, MLEN, clen, RSpstr)
               FDval(1) = wmspiv(i1, clen)
               CCnt(1) = clen / FLen(1)
               IF (retcod == 0) THEN
                  !               adding new value, blank out field to start
                  CALL zipc(FLen(1), BLnk, ZMntx1(1, 4))
               ELSE
                  !               put current value in screen text
                  j = psaval + i - 1
                  l = 0
                  DO k = 1, FLen(1), 4
                     l = l + 1
                     WRITE(ZMntxt(4)(k:k + 3), 99001) Tibuff(j + l - 1)
                  END DO
               END IF
            END IF
            !           set some other screen parms
            CFld = 1
            QFlag = 0
            ZHllin = FLin(CFld)
            ZHlcol = SCol(CFld)
            ZHllen = FLen(CFld)
            ZCrlin = ZHllin + 1
            ZCrcol = ZHlcol + 1
            !           always turn off parameter init flag
            SPinit = 0
            !           and screen name flag
            ZWnflg = 0

            !           now get attribute value
            CALL zedt0m(i0, iret)
            IF (iret/=-1) THEN

               IF (iret == 1) THEN
                  !           user exited w/'Next' command, put value onto WDM record
                  j = psaval + i - 1
                  IF (Satyp == 1) THEN
                     Tibuff(j) = chrint(i10, ZMntx1(1, 4))
                  ELSE IF (Satyp == 2) THEN
                     Trbuff(j) = chrdec(i10, ZMntx1(1, 4))
                  ELSE IF (Satyp == 3) THEN
                     l = 0
                     DO k = 1, FLen(1), 4
                        l = l + 1
                        READ(ZMntxt(4)(k:k + 3), 99001) Tibuff(j + l - 1)
                     END DO
                  ELSE IF (Satyp == 4) THEN
                     dval = chrdpr(i10, ZMntx1(1, 4))
                     Trbuff(j) = dval
                  END IF
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END DO

   ELSE
      !       error, out of room
      Errflg = 1
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a4)

END SUBROUTINE wdsaam
