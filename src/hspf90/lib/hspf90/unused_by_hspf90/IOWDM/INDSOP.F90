!

SUBROUTINE indsop(Messfl, Wdmfl, Fe, Ot, Lpth, Pthnam, Dstype, Dsstat, Dscfrm, Dsninc, Dsn, Retc)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lpth
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Fe
   INTEGER, INTENT(IN) :: Ot
   CHARACTER(8), INTENT(IN), DIMENSION(Lpth) :: Pthnam
   INTEGER, INTENT(IN) :: Dstype
   INTEGER, INTENT(IN) :: Dsstat
   INTEGER, INTENT(IN) :: Dscfrm
   INTEGER, INTENT(IN) :: Dsninc
   INTEGER, INTENT(INOUT) :: Dsn
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER :: dsnf, dsnflg, opt, ret, rtc, sgrp
   INTEGER, SAVE :: sclu
   EXTERNAL indsgt, indslc, indssp, infree, qresp, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     For new data set being processed, either add a new
   !     data set and attributes to the wdm file or identify an
   !     existing data set to be used.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     WDMFL  - Fortran unit number of wdm file
   !     FE     - Fortran unit number for debugging output
   !     OT     - Fortran unit number for optional summary output
   !     LPTH   - number of window paths
   !     PTHNAM - array of window paths
   !     DSTYPE - data-set type
   !              1 - time series
   !              2 - table
   !     DSSTAT - data-set status
   !              1 - new data set
   !              2 - find a matching data set
   !              3 - enter existing data set
   !     DSCFRM - confirm data-set numbers, space, and attributes
   !              1 - never
   !              2 - first
   !              3 - all
   !     DSNINC - increment for successive new data sets
   !     DSN    - data set for output
   !     RETC   - return code

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     OPT    - processing option flag
   !              1 - ask about data set number and DSSTAT
   !              2 - ask user for time attributes and space
   !              3 - ask user for descriptive attributes
   !              4 - continue processing time series

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA sclu/104/

   !     + + + END SPECIFICATIONS + + +

   !     initialize flags
   Retc = 0
   dsnflg = 0
   !     get a free dsn
   CALL infree(Wdmfl, Dstype, Dsn, Dsninc, dsnf, ret)

   !     determine what and how to add to dsn
   IF (Dscfrm > 1 .AND. ret == 0) THEN
      !       confirm dsn, space, and attributes with user
      !       initial opt for location and description
      opt = 2
      Loop_1_1: DO
         IF (Dsstat == 3) THEN
            !           user will specify dsn, include opt 4
            IF (Dstype == 1) THEN
               !             opt:  1-continue, 2-loc&descr, 3-space&time, 4-dsn
               sgrp = 1
            ELSE
               !             opt:  1-continue, 2-loc&descr, 3-space, 4-dsn
               sgrp = 2
            END IF
            !           dsn is new or will be found
         ELSE IF (Dstype == 1) THEN
            !             opt:  1-continue, 2-loc&descr, 3-space&time
            sgrp = 3
         ELSE
            !             opt:  1-continue, 2-loc&descr, 3-space
            sgrp = 4
         END IF
         CALL zwnsop(Lpth, Pthnam)
         CALL qresp(Messfl, sclu, sgrp, opt)
         IF (opt == 2) THEN
            !           location and description attributes
            CALL indslc(Messfl, Lpth, Pthnam, rtc)
            !           now default to space&time
            opt = 3
         ELSE IF (opt == 3) THEN
            !           space allocation and/or time attr
            CALL indssp(Messfl, Lpth, Pthnam, Dstype, rtc)
            !           now default to data set
            opt = 4
         ELSE IF (opt == 4) THEN
            !           data-set number
            CALL indsgt(Messfl, Wdmfl, Fe, Lpth, Pthnam, Dsstat, Dscfrm, Dstype, Dsninc, Dsn, &
                  & Retc)
            IF (Retc == 1) THEN
               !             found or created new data set
               dsnflg = 1
            ELSE
               !             some problem
               dsnflg = 0
            END IF
         END IF
         IF (opt == 1) EXIT Loop_1_1
      END DO Loop_1_1
      !       end of loop to confirm dsn, space and attributes
   END IF

   !       user did not select a dsn, do it
   IF (dsnflg == 0) CALL indsgt(Messfl, Wdmfl, Fe, Lpth, Pthnam, Dsstat, Dscfrm, Dstype, Dsninc, &
         & Dsn, Retc)

END SUBROUTINE indsop


SUBROUTINE indslc(Messfl, Lpth, Pthnam, Rtc)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lpth
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), DIMENSION(Lpth) :: Pthnam
   INTEGER, INTENT(OUT) :: Rtc
   !
   ! Local variable declarations
   !
   INTEGER :: again, rtcmnd, ver
   INTEGER, DIMENSION(4), SAVE :: numc, numi, numr, sgrp
   INTEGER, SAVE :: sclu
   EXTERNAL q1edit, q1init, qgetct, qgeti, qgetr, qsetct, qseti, qsetr, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Asks user to confirm/modify location and description attributes.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     LPTH   - number of window paths
   !     PTHNAM - array of window paths
   !     RTC    - ?????

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA sclu/104/, sgrp/10, 11, 12, 13/, numi/7, 3, 5, 1/, numr/7, 0, 4, 0/, numc/7, 4, 3, 3/

   !     + + + END SPECIFICATIONS + + +

   !     determine version for location and description info
   ver = AVer
   !       unknown version, use minimum question
   IF (ver < 1 .OR. ver > 4) ver = 4
   Loop_1_1: DO

      again = 0
      !       set path name and initialize question
      CALL zwnsop(Lpth, Pthnam)
      CALL q1init(Messfl, sclu, sgrp(ver))
      !       istaid & additional integer attributes
      CALL qseti(numi(ver), AIval(13))
      !         real attributes
      IF (numr(ver) > 0) CALL qsetr(numr(ver), ARval(2))
      !       staid,tstype,stanam, & additional character attributes
      CALL qsetct(numc(ver), AClen(1), ACLONG, ACval(1))
      !       edit the screen
      CALL q1edit(rtcmnd)

      IF (rtcmnd == 1) THEN
         !         user wants to continue, set values
         CALL qgeti(numi(ver), AIval(13))
         IF (numr(ver) > 0) CALL qgetr(numr(ver), ARval(2))
         CALL qgetct(numc(ver), AClen(1), ACLONG, ACval(1))
         Rtc = 1
      ELSE IF (rtcmnd == -1) THEN
         !         oops, try again
         again = 1
      ELSE
         !         assume prev, leave attributes unchanged
         Rtc = 2
      END IF
      IF (again/=1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE indslc


SUBROUTINE indssp(Messfl, Lpth, Pthnam, Dstype, Rtc)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lpth
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), DIMENSION(Lpth) :: Pthnam
   INTEGER, INTENT(IN) :: Dstype
   INTEGER, INTENT(OUT) :: Rtc
   !
   ! Local variable declarations
   !
   INTEGER :: again, num, retc, rtcmnd, sgrp
   INTEGER, SAVE :: len3, sclu
   CHARACTER(8), DIMENSION(3), SAVE :: path
   EXTERNAL ckspac, q1edit, q1init, qgetco, qgeti, qgetr, qsetco, qseti, qsetr, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Ask the user to verify/modify space allocation and time attributes

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     LPTH   - number of window paths
   !     PTHNAM - array of window paths
   !     RTC    - ?????

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALZATIONS + + +
   DATA sclu, len3, path/104, 3, "I", "&", "PS"/

   !     + + + END SPECIFICATIONS + + +

   path(2) = Pthnam(1)
   IF (Dstype == 1) THEN
      Loop_1_1: DO
         !       space allocation and time attributes
         again = 0
         sgrp = 20
         CALL zwnsop(Lpth, Pthnam)
         CALL q1init(Messfl, sclu, sgrp)
         !         initialize fields
         !         tcode, tgroup (adjusted), tsform, compfg, vbtime
         AIval(2) = AIval(2) - 2
         num = 5
         CALL qsetco(num, AIval(1))
         !         tsbyr,tsstep, max # attr, max space for attr, max groups
         num = 5
         CALL qseti(num, AIval(6))
         !         tsfill
         num = 1
         CALL qsetr(num, ARval(1))
         !         edit the screen
         CALL q1edit(rtcmnd)
         IF (rtcmnd == 1) THEN
            !           user wants to continue, get values
            !           tcode, tgroup (adjusted), tsform, compfg, vbtime
            num = 5
            CALL qgetco(num, AIval(1))
            AIval(2) = AIval(2) + 2
            !           tsbyr, tsstep, max # attr, max space for attr, max groups
            num = 5
            CALL qgeti(num, AIval(6))
            !           tsfill
            num = 1
            CALL qgetr(num, ARval(1))
            CALL ckspac(Messfl, len3, path, AIval(8), AIval(9), AIval(10), AIval(11), AIval(12), &
                  & retc)
            IF (retc == 0) THEN
               !             data set space allocation is ok
               Rtc = 1
            ELSE
               !             problem with data set space allocation, try again
               again = 1
            END IF
         ELSE IF (rtcmnd == -1) THEN
            !           oops, try again
            again = 1
         ELSE
            !           leave space allocation and time attr unchanged, adjust tgroup
            AIval(2) = AIval(2) + 2
            Rtc = 2
         END IF
         IF (again/=1) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      Loop_1_2: DO
         !       space allocation
         again = 0
         sgrp = 21
         CALL zwnsop(Lpth, Pthnam)
         CALL q1init(Messfl, sclu, sgrp)
         !         initialize fields: max # attr, max space for attr, max groups
         num = 3
         CALL qseti(num, AIval(8))
         !         edit the screen
         CALL q1edit(rtcmnd)
         IF (rtcmnd == 1) THEN
            !           get values from screen
            num = 3
            CALL qgeti(num, AIval(8))
            CALL ckspac(Messfl, len3, path, AIval(8), AIval(9), AIval(10), AIval(11), AIval(12), &
                  & retc)
            IF (retc == 0) THEN
               !             data set space allocation is ok
               Rtc = 1
            ELSE
               !             problem with data set space allocation, try again
               again = 1
            END IF
         ELSE IF (rtcmnd == -1) THEN
            !           oops, try again
            again = 1
         ELSE
            !           leave space unchanged
            Rtc = 2
         END IF
         IF (again/=1) EXIT Loop_1_2
      END DO Loop_1_2
   END IF

END SUBROUTINE indssp


SUBROUTINE indsgt(Messfl, Wdmfl, Fe, Lpth, Pthnam, Dsstat, Dscfrm, Dstype, Dsninc, Dsn, Retc)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: DSNMX = 1
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lpth
   INTEGER, INTENT(IN) :: Messfl
   INTEGER :: Wdmfl
   INTEGER :: Fe
   CHARACTER(8), DIMENSION(Lpth) :: Pthnam
   INTEGER, INTENT(IN) :: Dsstat
   INTEGER :: Dscfrm
   INTEGER :: Dstype
   INTEGER :: Dsninc
   INTEGER :: Dsn
   INTEGER, INTENT(INOUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER :: dsnf, dsnknt, dsnmax, psa, ret, stat, tcode, tsstep, wdmnw
   INTEGER, DIMENSION(DSNMX) :: dsnfnd
   EXTERNAL inatrb, indsfn, infree, prwmse, wddscl, wdlbax, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Gets the number of the data set to which the new data should
   !     be placed.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     LPTH   - number of window paths
   !     PTHNAM - array of window paths
   !     DSSTAT - status of data set
   !              1 - new
   !              2 - look for a match
   !              3 - existing, to be supplied
   !              4 - copy attributes from dsn to new dsn+dsninc
   !     DSCFRM - confirm data set numbers, space, and attributes
   !              1 - none
   !              2 - first
   !              3 - all
   !     DSTYPE - type of data set
   !              1 - time
   !              2 - table
   !     DSNINC - increment for new data sets
   !     DSN    - data-set number
   !     RETC   - return code
   !               1 - successful
   !              -1 - problem adding attributes

   !     + + + COMMONS + + +

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   stat = Dsstat
   dsnmax = DSNMX
   wdmnw = Wdmfl
   IF (stat == 2) THEN
      !       try to find a matching data set
      IF (Dstype == 1) THEN
         !         time series attributes
         tsstep = AIval(7)
         tcode = AIval(1)
      ELSE
         !         not time series
         tsstep = 0
         tcode = 0
      END IF
      !       look for the data set
      CALL indsfn(Wdmfl, Dstype, ACval(17), ACval(1), AIval(13), tsstep, tcode, dsnmax, dsnfnd, &
            & dsnknt)
      IF (dsnknt == 1) THEN
         !         found a single matching data set, use it
         Dsn = dsnfnd(1)
         Retc = 1
      ELSE
         !         found no or multiple matching data sets, create a new one
         stat = 1
      END IF
   END IF

   IF (stat == 3) THEN
      !       use standard select to get data set number
      dsnknt = 0
      CALL zipi(dsnmax, dsnknt, dsnfnd)
      CALL prwmse(Messfl, Wdmfl, dsnmax, Pthnam, dsnfnd, dsnknt)
      IF (dsnknt == 1) THEN
         !         single data set selected
         Dsn = dsnfnd(1)
         Retc = 1
      ELSE
         !         no data set selected, default to create
         stat = 1
      END IF
   END IF

   IF (stat == 4) THEN
      !       copy attributes from dsn to new dsn+dsninc, is dsn+dsninc free?
      CALL infree(Wdmfl, Dstype, Dsn, Dsninc, dsnf, ret)
      IF (ret == 0) THEN
         !         found data set to be free, copy in dsn attributes
         CALL wddscl(Wdmfl, Dsn, wdmnw, dsnf, Dstype, ret)
         IF (ret == 0) THEN
            !           attributes successfully copied into new dsn
            Dsn = dsnf
         ELSE
            !           problem copying attributes, create a new data set
            stat = 1
         END IF
         Retc = 1
      ELSE
         !         problem finding free dsn, try creating a new dsn
         stat = 1
      END IF
   END IF

   IF (stat == 1) THEN
      !       new data set, get free dsn
      CALL infree(Wdmfl, Dstype, Dsn, Dsninc, dsnf, ret)
      IF (ret == 0) THEN
         !         add data set
         Dsn = dsnf
         CALL wdlbax(Wdmfl, Dsn, Dstype, AIval(11), AIval(12), AIval(8), AIval(9), AIval(10), psa)
         Retc = 1
      ELSE
         !         couldn't find a free dsn
         Retc = -1
      END IF
   END IF

   IF (Retc == 1 .AND. stat/=3) THEN
      !       data set found, copied, or created, add/update attributes
      CALL inatrb(Messfl, Fe, Wdmfl, Dsn, ret)
      !         problem, set return code
      IF (ret/=0) Retc = -1
   END IF

END SUBROUTINE indsgt


SUBROUTINE initbc(Messfl, Abndx, Abname)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'PBCATR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(OUT), DIMENSION(200) :: Abndx
   CHARACTER(1), DIMENSION(6, 200) :: Abname
   !
   ! Local variable declarations
   !
   INTEGER :: cont, init, ipt, j, olen, sgrp
   INTEGER, SAVE :: len6, sclu
   CHARACTER(3) :: temp
   CHARACTER(1), DIMENSION(26) :: txt
   EXTERNAL copyc, wmsgtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Inintialize arrays for attribute identification for
   !     basin characteristics.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     ABNDX  - array containing attribute numbers for the
   !              basin characteristics
   !     ABNAME - array containing attribute name for the basin
   !              characteristics

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !          missing value indicators for attributes
   DATA sclu, len6/106, 6/

   !     + + + END SPECIFICATIONS + + +

   !     get basin characteristics attribute names and index numbers
   sgrp = 1
   init = 1
   ipt = 0
   Loop_1_1: DO
      !       get the next line from the message file
      olen = 26
      CALL wmsgtt(Messfl, sclu, sgrp, init, olen, txt, cont)
      init = 0
      ipt = ipt + 1
      CALL copyc(len6, txt(19), Abname(1, ipt))
      WRITE(temp, 99002)(txt(j), j = 15, 17)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(6A1)
      READ(temp, 99001) Abndx(ipt)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(i3)
      IF (ipt >= 200) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE initbc


SUBROUTINE inoptn(Messfl, Lpth, Pthnam, Optv, Opts, Dsns, Clnd, Rtc)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAX = 5
   !
   ! Dummy argument declarations
   !
   INTEGER :: Lpth
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), DIMENSION(Lpth) :: Pthnam
   INTEGER, INTENT(IN) :: Optv
   INTEGER, DIMENSION(3) :: Opts
   INTEGER, DIMENSION(3) :: Dsns
   INTEGER, DIMENSION(2) :: Clnd
   INTEGER, INTENT(OUT) :: Rtc
   !
   ! Local variable declarations
   !
   INTEGER :: again, opt, rtcmnd
   INTEGER, DIMENSION(MAX), SAVE :: calen, dslen, opcnt, oplen, sgrp
   INTEGER, DIMENSION(3, MAX), SAVE :: mnsel, mxsel
   INTEGER, SAVE :: sclu
   EXTERNAL q1edit, q1init, qgetco, qgeti, qgetop, qsetco, qseti, qsetop, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Returns processing options for inputting data

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     LPTH   - number of window paths
   !     PTHNAM - array of window paths
   !     OPTV   - indicator flag for version of options screen
   !              1: dscfrm, dsstat, dsn, dsninc
   !              2: dscfrm, dsstat, dstype, dsn, dsninc
   !              3: dscfrm, dsstat, dstype, dsn, dsninc
   !              4: dscfrm, dsstat, dsn, dsni, dsnj
   !              5: dscfrm, dsstat, dsn, dsni, dsnj
   !     OPTS   - array containing option flags
   !              OPTV=1: dscfrm:1-no,2-first,3-all
   !                      dsstat:1-new,2-find,3-enter
   !                      not used
   !                =2,3: dscfrm:1-no,2-first,3-all
   !                      dsstat:1-new,2-find,3-enter
   !                      dstype:1-time,2-table
   !                  =4: dscfrm:1-no,2-first dsn,3-each sta,4-all nday
   !                      dsstat:1-new,2-find,3-enter
   !                      not used
   !                  =5: dscfrm: 1-no,2-first column,3-all columns
   !                      dsstat:1-new,2-find,3-enter
   !                      not used
   !     DSNS   - data-set number and increment information
   !              OPTV=1: dsn: starting dsn
   !                      dsninc: increment between new data sets
   !                      not used
   !                =2,3: same as 1
   !                  =4: dsn: starting dsn
   !                      dsni: increment between n-day
   !                      dsnj: increment between stations
   !                  =5: dsn: starting dsn
   !                      dsni: increment between columns
   !                      dsnj: increment between files
   !     CLND   - begin and end months of the year or season
   !              used only with OPT=2.
   !              1 - January, ..., 12 - December
   !              calendar year = 1, 12
   !              water year = 10, 9
   !              climatic year = 4, 3
   !              summer = 6, 9
   !     RTC    - return code from screen edit

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sclu/103/, sgrp/10, 11, 12, 13, 14/opcnt/2, 3, 3, 2, 2/oplen/2, 3, 3, 2, 2/dslen/2, 2, 2, &
         & 3, 3/calen/0, 2, 0, 0, 0/mxsel/1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 0/mnsel/1, 1, 0&
         , &
         & 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 0/

   !     + + + END SPECIFICATIONS + + +

   !     set version of option screen to be used
   opt = Optv
   !       version is out of range, use default of simplest version
   IF (opt < 1 .OR. opt > MAX) opt = 1
   Loop_1_1: DO

      again = 0
      !       set path name and initialize question
      CALL zwnsop(Lpth, Pthnam)
      CALL q1init(Messfl, sclu, sgrp(opt))
      !       set options: dscfrm, dsstat[, dstype]
      CALL qsetop(opcnt(opt), oplen(opt), mxsel(1, opt), mnsel(1, opt), Opts)
      !       set dsns: start, inc1[, inc2]
      CALL qseti(dslen(opt), Dsns)
      !         set begin and end months for calendar or season
      IF (opt == 2) CALL qsetco(calen(opt), Clnd)

      !       edit the screen
      CALL q1edit(rtcmnd)

      IF (rtcmnd == 1) THEN
         !         user wants to accept and move on to next screen
         !         get options
         CALL qgetop(oplen(opt), Opts)
         !         get dsn and increment[s]
         CALL qgeti(dslen(opt), Dsns)
         !           get calendar or season
         IF (opt == 2) CALL qgetco(calen(opt), Clnd)
         Rtc = 1
      ELSE IF (rtcmnd == -1) THEN
         !         oops, try again
         again = 1
      ELSE IF (rtcmnd == 2) THEN
         !         return to previous screen, no changes
         Rtc = 2
      ELSE
         !         unexpected command, no changes
         Rtc = 2
      END IF
      IF (again/=1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE inoptn
