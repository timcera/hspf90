!

SUBROUTINE prwdst(Messfl, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDSN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: pthnam
   INTEGER :: resp, sclu, sgrp
   EXTERNAL prntxt, prwmla, prwmld, prwmre, prwmse, prwmsl, prwmst, qresp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     process WDMSFL datasets

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 26
   resp = 0
   pthnam = "D       "

   !       Datasets menu
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         process WDMSFL Timeseries data values
      CALL prwmst(Messfl, Wdmsfl, DSNBMX, DSnbuf, DSncnt)
      GOTO 200
   CASE (3)

      !         select WDMSFL datasets
      CALL prwmse(Messfl, Wdmsfl, DSNBMX, pthnam, DSnbuf, DSncnt)
      GOTO 200
   CASE (4)

      !         delete old datasets
      IF (DSncnt > 0) THEN
         !           data sets in buffer to delete
         CALL prwmld(Messfl, Wdmsfl, sclu, DSNBMX, DSncnt, DSnbuf)
      ELSE
         !           no data sets to delete
         sgrp = 2
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (5)

      !         renumber WDMSFL datasets
      CALL prwmre(Messfl, Wdmsfl, sclu, DSNBMX, DSncnt, DSnbuf)
      GOTO 200
   CASE (6)

      !         add a new dataset
      CALL prwmla(Messfl, Wdmsfl)

      !         return to Opening screen
      GOTO 200
   CASE (7)
      GOTO 200
   END SELECT

   !         process WDMSFL dataset attributes
   CALL prwmsl(Messfl, Wdmsfl, DSNBMX, DSnbuf, DSncnt)

   200 IF (resp/=7) GOTO 100

END SUBROUTINE prwdst


!TMP      SUBROUTINE   PRWMSD
!TMP     I                    (MESSFL,WDMSFL,SCLU,DSNBMX,
!TMP     M                     DSNBUF,DSNCNT)

!     + + + PURPOSE + + +
!     processes WDMSFL data values

!     + + + DUMMY ARGUMENTS + + +
!TMP      INTEGER   MESSFL,WDMSFL,SCLU,DSNBMX,DSNCNT
!TMP      INTEGER   DSNBUF(DSNBMX)

!     + + + ARGUMENT DEFINITIONS + + +
!     MESSFL - Fortran unit number of ANNIE message file
!     WDMSFL - Fortran unit number of WDM file
!     SCLU   - cluster containing messages for this routine
!     DSNBMX - maximum size of DSN array
!     DSNBUF - array of dataset numbers
!     DSNCNT - count of datasets to work with

!     + + + LOCAL VARIABLES + + +
!TMP      INTEGER   SGRP, DSTYP

!     + + + EXTERNALS + + +
!TMP      EXTERNAL  QRESP, PRWMST
!TMP      EXTERNAL  PRNTXT
!PRH  EXTERNAL  PRWMSX

!     + + + END SPECIFICATIONS + + +

!TMP 10   CONTINUE
!TMPC       what type of data to work with?
!TMP        SGRP = 10
!TMP        DSTYP= 1
!TMP        CALL QRESP (MESSFL,SCLU,SGRP,DSTYP)

!TMP        GO TO (100,200,300,400), DSTYP

!TMP 100    CONTINUE
!TMPC         timeseries
!TMP          CALL PRWMST (MESSFL,WDMSFL)
!TMP          GO TO 900

!TMP 200    CONTINUE
!TMPC         table
!PRH          CALL PRWMSX (MESSFL,WDMSFL,DSNBMX,
!PRH     M                 DSNBUF,DSNCNT)
!TMPC         *** tables not currently implemented ***
!TMP          SGRP= 11
!TMP          CALL PRNTXT (MESSFL,SCLU,SGRP)
!TMP          GO TO 900

!TMP 300    CONTINUE
!TMPC         dlg
!TMPC         CALL PRWMDL (MESSFL,WDMSFL)
!TMPC         *** dlg not currently implemented ***
!TMP          SGRP= 11
!TMP          CALL PRNTXT (MESSFL,SCLU,SGRP)
!TMP          GO TO 900

!TMP 400    CONTINUE
!TMPC         done
!TMP          GO TO 900

!TMP 900    CONTINUE

!TMP      IF (DSTYP.NE.4) GO TO 10

!TMP      RETURN
!TMP      END

SUBROUTINE prwmld(Messfl, Wdmsfl, Sclu, Dsnbmx, Dsncnt, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnbmx
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Dsnbmx) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER :: ans, cdsn, drec, gpflg, i, i0, i1, i12, i20, ilen, iret, j, retc, retcod, sgrp
   INTEGER, DIMENSION(7), SAVE :: codes
   INTEGER, DIMENSION(12) :: date
   INTEGER, EXTERNAL :: lenstr
   INTEGER, SAVE :: numc
   CHARACTER(1), DIMENSION(78) :: tbuff
   EXTERNAL pmxtxi, prntxt, qresp, wddsck, wddsdl, wdsalv, wtfndt, zbldwr, zgtret, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     deletes datasets from the WDMSFL after
   !     asking the user to verify the dataset to delete

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - cluster containing messages for this routine
   !     DSNBMX - maximum size of DSN array
   !     DSNCNT - count of datasets to delete
   !     DSN    - array of DSNCNT dataset numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !                  numc tstype staid istaid tcode tsstep descrp stanam
   DATA numc/7/, codes/1, 2, 51, 17, 33, 10, 45/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i12 = 12
   i20 = 20

   cdsn = 1
   !     make prev available
   i = 16
   CALL zstcma(i, i1)
   Loop_1_2: DO
      !       get info on dsn to be deleted
      CALL wddsck(Wdmsfl, Dsn(cdsn), drec, retc)
      IF (retc == 0) THEN
         !         list selected attributes of dsn
         sgrp = 40
         CALL pmxtxi(Messfl, Sclu, sgrp, i20, i1, -i1, i1, Dsn(cdsn))
         !         list basic set of attributes
         DO i = 1, numc
            !           output a line for each attribute found on data set
            IF (i/=3 .OR. retcod/=0) THEN
               !             keeps both STAID and ISTAID from being output,
               !             thus saving extra line needed to fit menu in data window
               CALL wdsalv(Messfl, Wdmsfl, drec, codes(i), tbuff, retcod)
               IF (retcod == 0) THEN
                  !               output buffer showing attribute and value
                  j = 78
                  ilen = lenstr(j, tbuff)
                  CALL zbldwr(ilen, tbuff, i0, -i1, j)
               END IF
            END IF
         END DO
         !         period of record
         gpflg = 1
         CALL wtfndt(Wdmsfl, Dsn(cdsn), gpflg, drec, date(1), date(7), retcod)
         IF (retcod == 0) THEN
            !           data available from __ to __
            sgrp = 41
            CALL pmxtxi(Messfl, Sclu, sgrp, i20, -i1, -i1, i12, date)
         END IF
      ELSE
         !         no information available for dsn __
         sgrp = 42
         CALL pmxtxi(Messfl, Sclu, sgrp, i20, i1, -i1, i1, Dsn(cdsn))
      END IF
      !       save screen
      CALL zmnsst
      !       ok? (1-NO,2-YES)
      ans = 1
      sgrp = 43
      CALL qresp(Messfl, Sclu, sgrp, ans)
      !       get user exit command value
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !         user wants to continue with deleting
         IF (ans == 2) THEN
            !           ok to delete
            CALL wddsdl(Wdmsfl, Dsn(cdsn), retcod)
            IF (retcod == 0) THEN
               !             report that we're done
               sgrp = 44
               CALL prntxt(Messfl, Sclu, sgrp)
               !             cant have nonexistant datasets in the buffer
               i = cdsn
               IF (i < Dsncnt) THEN
                  Loop_2_1: DO
                     Dsn(i) = Dsn(i + 1)
                     i = i + 1
                     IF (i >= Dsncnt) EXIT Loop_2_1
                  END DO Loop_2_1
               END IF
               Dsn(i) = 0
               Dsncnt = Dsncnt - 1
            ELSE
               !             dataset not found to delete
               sgrp = 45
               CALL prntxt(Messfl, Sclu, sgrp)
               cdsn = cdsn + 1
            END IF
         ELSE
            !           don't delete this one
            sgrp = 45
            CALL prntxt(Messfl, Sclu, sgrp)
            cdsn = cdsn + 1
         END IF
      END IF
      IF (iret/=1 .OR. Dsn(cdsn) <= 0) THEN

         !     turn off prev
         i = 16
         CALL zstcma(i, i0)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE prwmld


SUBROUTINE prwmre(Messfl, Wdmsfl, Sclu, Dsnbmx, Dsncnt, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnbmx
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Dsnbmx) :: Dsnbuf
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3) :: cval
   INTEGER :: i, i0, i1, i2, inum, ndsinc, ndsn, nrec, odsend, odsinc, odsn, odsstr, orec, retc, &
         & sgrp
   INTEGER, DIMENSION(5) :: ival
   REAL :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff
   EXTERNAL pmxtxi, prntxi, qrespm, wddsck, wddsrn, zgtret, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine to renumber a dataset

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - cluster containing messages for this routine
   !     DSNBMX - maximum size of DSN array
   !     DSNCNT - count of datasets to work with
   !     DSNBUF - array of dataset numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   !     make prev available
   i = 4
   CALL zstcma(i, i1)
   !     what dataset do you want to renumber and whats new number?
   ival(1) = -999
   ival(2) = -999
   ival(3) = 1
   ival(4) = -999
   ival(5) = 1
   inum = 5
   sgrp = 20
   CALL qrespm(Messfl, Sclu, sgrp, inum, i1, i1, ival, rval, cval, tbuff)
   !     return code
   CALL zgtret(i)
   IF (i == 1) THEN
      !       user wants to continue
      odsstr = ival(1)
      IF (ival(2) > odsstr) THEN
         !         ending data-set number entered
         odsend = ival(2)
      ELSE
         !         set ending data set to starting data set
         odsend = odsstr
      END IF
      odsinc = ival(3)
      ndsn = ival(4)
      ndsinc = ival(5)
      DO odsn = odsstr, odsend, odsinc
         !         loop through range of old data-set numbers
         CALL wddsck(Wdmsfl, odsn, orec, retc)
         IF (retc/=0) THEN
            !           dataset doesn't exist
            sgrp = 21
            CALL prntxi(Messfl, Sclu, sgrp, odsn)
         ELSE
            CALL wddsck(Wdmsfl, ndsn, nrec, retc)
            IF (retc == 0) THEN
               !             dataset number already being used
               sgrp = 22
               CALL prntxi(Messfl, Sclu, sgrp, ndsn)
            ELSE
               !             change DSN on dataset label
               CALL wddsrn(Wdmsfl, odsn, ndsn, retc)
               sgrp = 23
               ival(1) = odsn
               ival(2) = ndsn
               CALL pmxtxi(Messfl, Sclu, sgrp, i2, i0, i0, i2, ival)

               IF (Dsncnt > 0) THEN
                  !               check DSN buffer for renumbered datasets
                  DO i = 1, Dsncnt
                     !                   old dataset number was in buffer, change DSNBUF
                     IF (odsn == Dsnbuf(i)) Dsnbuf(i) = ndsn
                  END DO
               END IF
            END IF
         END IF
         !         increment new data-set number
         ndsn = ndsn + ndsinc
      END DO
   END IF
   !     turn off prev
   i = 4
   CALL zstcma(i, i0)

END SUBROUTINE prwmre


SUBROUTINE anvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     ann library.

   !     + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !     + + + END SPECIFICATIONS + + +

   INCLUDE 'FVERSN.INC'

END SUBROUTINE anvrsn
