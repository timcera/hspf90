! SUBROUTINE wdgtat was moved from '../WDMESS.F90'
SUBROUTINE wdgtat(wdmsfl, dsn, sapos, saind, saval)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  retrieve search attributes by position in label

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: sapos
   INTEGER, INTENT(OUT) :: saind
   INTEGER, INTENT(OUT), DIMENSION(256) :: saval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  SAPOS  - search attribute position
   !  SAIND  - search attribute id
   !  SAVAL  - search attribute value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, psa, psapos, psastr, retcod, rind, rrec, sacnt, salen

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wddsck(wdmsfl, dsn, rrec, retcod)
   IF (retcod == 0) THEN
      !     what dsn type?
      rind = wdrcgo(wdmsfl, rrec)
      i = 10
      psa = wibuff(i, rind)
      sacnt = wibuff(psa, rind)
      psastr = wibuff(psa + 1, rind)
      psapos = psa + (2 * sapos)
      IF (sapos < sacnt) THEN
         salen = wibuff(psapos + 3, rind) - wibuff(psapos + 1, rind)
      ELSE IF (sapos == sacnt) THEN
         salen = wibuff(11, rind) - wibuff(psapos + 1, rind)
      ELSE
         salen = 0
      END IF
      IF (sapos == 1) THEN
         !        WRITE(*,*) SACNT, PSASTR,PSAPOS
      END IF
      IF (salen > 0) THEN
         saind = wibuff(psapos, rind)
         j = wibuff(psapos + 1, rind) - 1
         DO i = 1, salen
            saval(i) = wibuff(i + j, rind)
            IF (i == 1) THEN
               !              WRITE(*,*) SAPOS,SALEN,SAIND,J,SAVAL(I)
            END IF
         END DO
      ELSE
         !        done
         saind = 0
      END IF
   ELSE
      saind = 0
   END IF

END SUBROUTINE wdgtat
