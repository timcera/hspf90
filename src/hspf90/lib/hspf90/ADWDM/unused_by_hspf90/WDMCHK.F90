! SUBROUTINE wdmchk was moved from '../WDMCHK.F90'
SUBROUTINE wdmchk(wdmsfl, retcod)
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  check WDM pointer chains

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  RETCOD - Return code - 0 OK, -13 pointer count does not match available data

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: atfg, cnt, dsn, ndsn, odsn, pfdsn, retc, rind, rrec, tcnt, typ
   CHARACTER(64) :: fname
   LOGICAL :: open

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   retcod = 0
   typ = 0

   INQUIRE(UNIT = 99, opened=open)
   IF (open .EQV. .FALSE.) RETURN
   loop_1_3: DO

      !     WRITE(99,2010) 'WDMCHK,PTSNUM:', WDMSFL,PTSNUM
      !     loop looking by type
      typ = typ + 1
      !     WRITE(99,*) '  TYPE:',TYP
      !     bring file definition record into memory
      rrec = 1
      rind = wdrcgo(wdmsfl, rrec)
      !     calculate pointers within file definition record
      pfdsn = ptsnum + (typ - 1) * 2 + 1
      ndsn = wibuff(pfdsn, rind)
      tcnt = wibuff(ptsnum + (typ - 1) * 2, rind)

      IF (ndsn/=0) THEN
         !        WRITE(99,*) '    NO DATASETS'
         !        WRITE(99,*) '    LOOKING FOR ',TCNT,' DATASETS'
         odsn = 0
         cnt = 0
         loop_2_2: DO
            !           loop to check datasets
            CALL wddsck(wdmsfl, ndsn, rrec, retc)
            rind = wdrcgo(wdmsfl, rrec)
            IF (ndsn == wibuff(2, rind)) THEN
               retcod = -13
               WRITE(99, *) "WDMCHK:dsn ", ndsn, " points to itself"
            ELSE IF (wibuff(1, rind) == odsn) THEN
               !              good chain
               !              WRITE(99,*) '    GOOD POINTERS FOR ',NDSN
               cnt = cnt + 1
               odsn = ndsn
               ndsn = wibuff(2, rind)
            ELSE
               retcod = -13
               WRITE(99, *) "WDMCHK:dsn ", wibuff(2, rind), " does not point back to", ndsn
            END IF
            IF (cnt >= tcnt .OR. ndsn <= 0 .OR. retcod/=0) THEN

               IF (cnt/=tcnt) THEN
                  !                 big problem
                  retcod = -13
                  WRITE(99, *) "WDMCHK:count for type ", typ, " does not match ", cnt, tcnt
                  WRITE(99, *) "****************"
                  WRITE(99, *) " BE SURE YOU HAVE A BACKUP OF YOUR WDM FILE!!!"
                  WRITE(99, *) " "
                  WRITE(99, *) " run WDIMEX with the following records piped "
                  WRITE(99, *) "   to STDIN"
                  WRITE(99, *) "   (delete 2nd rec if your wdm has attributes)"
                  WRITE(99, *) "   (may need to change the file name)"
                  WRITE(99, *) "   (be sure you have space for temp.exp)"
                  WRITE(99, *) " rename your wdm file to a dummy name"
                  WRITE(99, *) ' next run WDIMEX to import "temp.exp" to a new'
                  WRITE(99, *) "   file created with the name of your old file"
                  WRITE(99, *) "****************"
                  INQUIRE(UNIT = wdmsfl, name=fname)
                  WRITE(99, *) fname
                  WRITE(99, *) "c:\lib3.0\hspfmsg.wdm"
                  WRITE(99, *) "e"
                  WRITE(99, *) "temp.exp"
                  WRITE(99, *) " "
                  WRITE(99, *) "s"
                  !                 loop by dsn
                  dsn = 0
                  atfg = 0
                  loop_3_1: DO
                     dsn = dsn + 1
                     CALL wddsck(wdmsfl, dsn, rrec, retc)
                     IF (retc == 0) THEN
                        !                       valid dsn
                        WRITE(99, 99001) dsn

                        !                       + + + OUTPUT FORMATS + + +
                        99001 FORMAT(i5)
                        IF (atfg == 0) THEN
                           rind = wdrcgo(wdmsfl, dsn)
                           IF (wibuff(6, rind) <= 1) THEN
                              !                             first timeseries
                              WRITE(99, *) "A"
                              atfg = 1
                           END IF
                        END IF
                     END IF
                     IF (dsn >= 32000) THEN
                        WRITE(99, *) "0"
                        WRITE(99, *) "r"
                        EXIT loop_3_1
                     END IF
                  END DO loop_3_1
               END IF
               EXIT loop_2_2
            END IF
         END DO loop_2_2
      END IF
      IF (typ >= 9 .OR. retcod/=0) THEN

         IF (retcod/=0) WRITE(*, *) "WDMCHK:dsn ptr problem, see ERROR.FIL for details"
         EXIT loop_1_3
      END IF
   END DO loop_1_3

END SUBROUTINE wdmchk
