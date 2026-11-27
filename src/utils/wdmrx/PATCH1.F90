!!proprietary or closed source code
!
SUBROUTINE patch1
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Fix attribute SEADBG and SEADND conflict

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: atmsfl, dsaind, l, rdoflg, retcod, salen, satyp, wdmsfl
   CHARACTER(1), DIMENSION(16) :: buff
   CHARACTER(256) :: wdname

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL get_hspf_msg_file, wdatfx, wdbopn, wdflcl, wdsagy, wtgpsu

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     open error logging file
   OPEN(UNIT = 99, FILE="error.fil")

   atmsfl = 90
   rdoflg = 1
   Loop_1_1: DO
      !       look for message wdm file and try to open it
      CALL get_hspf_msg_file(wdname)
      CALL wdbopn(atmsfl, wdname, rdoflg, retcod)
      IF (retcod/=0) THEN
         !         problem finding message file, ask user for a file
         WRITE(*, 99003)
         99003 FORMAT(" Problem finding a wdm file that defines ", "attributes.", /, &
               &" Look for hspfmsg.wdm or message.wdm ", &
               "and enter the full path and file name", &
               & /, " (carriage return to exit this option):")
         READ(*, 99001) wdname
         IF (lenstr(64, wdname) > 0) THEN
            !           try user supplied message wdm
            CALL wdbopn(atmsfl, wdname, rdoflg, retcod)
         ELSE
            !           no wdm file found
            WRITE(*, 99004)
            99004 FORMAT(" Unable to open a required message wdm file.")
            STOP
         END IF
      END IF
      IF (retcod == 0) THEN
         !         check that 443 in supplied message file is character
         !         attribute datcre and not integer attribute seadbg.
         dsaind = 443
         CALL wdsagy(atmsfl, dsaind, buff, l, satyp, salen, l, l)
         IF (satyp/=3) THEN
            WRITE(*, 99002) buff, satyp, salen

            !     + + + OUTPUT FORMATS + + +
            99002 FORMAT(" ***** ", /, " ***** Problem with the supplied message wdm ", /, &
                  &" ***** file ", a, /, " ***** ", /, &
                  &" ***** file must be at least indicated version:", /, &
                  &" *****      message.wdm - libanne4.0", /, &
                  &" *****      hspfmsg.wdm - hsplib11.1", /, &
                  &" *****      swstms.wdm - swstat3.3", /, " ***** ")
            STOP
         END IF
      END IF
      IF (retcod == 0) THEN

         !     get name of user's wdm file
         WRITE(*, *) " Enter name of your WDM file: "
         READ(*, 99001) wdname
         !     open the WDM file
         wdmsfl = 91
         rdoflg = 0
         CALL wdbopn(wdmsfl, wdname, rdoflg, retcod)
         IF (retcod == 0) THEN
            !       open ok, check for and fix attribute 443/444 conflict
            CALL wdatfx(wdmsfl, 99)
            !       see how timeseries pointers are doing
            CALL wtgpsu(wdmsfl, 99)
            !       this will check bad pointer problem
            CALL wdflcl(wdmsfl)
         ELSE
            WRITE(*, *) " Error opening WDM file, RETCOD = ", retcod
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a64)

END SUBROUTINE patch1
