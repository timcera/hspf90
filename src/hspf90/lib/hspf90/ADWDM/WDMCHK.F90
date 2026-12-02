!

! SUBROUTINE wdmchk is unused by hspf90 and was moved to 'unused_by_hspf90/WDMCHK.F90'


SUBROUTINE wdatfx(wdmsfl, ofl)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  fix attribute 443/444 problem

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: ofl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  OFL    - Fortran unit number of output report file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dind, drec, dsaind, dsn, i, j, psa, psaval, psind, retc, rrec, samax

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get directory record
   drec = 1
   dind = wdrcgo(wdmsfl, drec)
   IF (wibuff(112, dind)/=0) THEN
      WRITE(ofl, *) "WDATFX:attribute 443/444 problem already fixed"
   ELSE
      WRITE(ofl, *) "WDATFX:begin fixing attribute 443/444 problem"
      dsn = 0
      !     loop by dsn
      50 dsn = dsn + 1
      CALL wddsck(wdmsfl, dsn, rrec, retc)
      IF (retc == 0) THEN
         !        valid dsn, check attributes
         dind = wdrcgo(wdmsfl, rrec)
         psa = wibuff(10, dind)
         samax = wibuff(psa, dind)
         IF (samax > 0) THEN
            !           some attributes to check
            i = 0
            loop_1_1: DO
               i = i + 1
               psind = psa + (i * 2)
               dsaind = wibuff(psind, dind)
               IF (dsaind == 443 .OR. dsaind == 444) THEN
                  !                 might be a problem
                  psaval = wibuff(psind + 1, dind)
                  j = wibuff(psaval, dind)
                  WRITE(ofl, *) "  checking", dsn, dsaind, j
                  IF (j >= 1 .AND. j <= 31) THEN
                     !                    we have a problem, fix it, new index #
                     wibuff(psind, dind) = dsaind + 3
                     CALL wdrcup(wdmsfl, dind)
                  END IF
               END IF
               IF (i >= samax) EXIT loop_1_1
            END DO loop_1_1
         END IF
      END IF
      IF (dsn < 32000) GOTO 50
      !     update directory to show fix made
      drec = 1
      dind = wdrcgo(wdmsfl, drec)
      wibuff(112, dind) = 1
      CALL wdrcup(wdmsfl, dind)
      WRITE(ofl, *) "  done attribute update"
   END IF

END SUBROUTINE wdatfx
