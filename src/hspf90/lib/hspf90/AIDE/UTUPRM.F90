!

SUBROUTINE anprgt(Prmind, Prmval)
   USE hspf_user_parameter_state, ONLY: uprmct, &
         uparms
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMESFL.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Prmind
   INTEGER, INTENT(OUT) :: Prmval
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: ufilfg
   EXTERNAL anprrd
   !
   ! End of declarations
   !

   !  get user parameter value, reads TERM.DAT on first entry
   !  if overlay is used, make first call to this routine from ROOT

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  PRMIND - user parameter index number
   !  PRMVAL - user parameter value

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ufilfg/0/

   !  + + + END SPECIFICATIONS + + +

   IF (Prmind > 0) THEN
      IF (ufilfg == 0) THEN
         !        need to fill in the user parameter common block
         CALL anprrd(MESSFL, UPrmct, UParms)
         ufilfg = 1
      END IF
      IF (Prmind > UPrmct) THEN
         !        no value available
         Prmval = -999
      ELSE
         !        return the value
         Prmval = UParms(Prmind)
      END IF
   ELSE IF (Prmind == -1) THEN
      !     special case for message file
      Prmval = MESSFL
   ELSE
      !     no value available
      Prmval = -999
   END IF

END SUBROUTINE anprgt


SUBROUTINE anprrd(Messfl, Uprmct, Uparms)

   IMPLICIT NONE(TYPE, EXTERNAL)

   INCLUDE 'PMXPRM.INC'

   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(OUT) :: Uprmct
   INTEGER, INTENT(OUT), DIMENSION(*) :: Uparms
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: aidpth
   CHARACTER(1), DIMENSION(80) :: apbuff
   CHARACTER(1), DIMENSION(44, MXPRM) :: apchvl
   INTEGER :: apclen, aprmcl, aprmgp, cont, i, init, ios, j, pthlen, uprmid, uprmvl, utrmfl
   INTEGER, DIMENSION(MXPRM) :: apmax, apmin
   CHARACTER(1), DIMENSION(6, MXPRM) :: aprmnm
   CHARACTER(1), DIMENSION(MXPRM) :: aprmty
   CHARACTER(64) :: filnam
   INTEGER, SAVE :: i44, i6, i64
   CHARACTER(12) :: iflnam
   INTEGER, EXTERNAL :: lenstr, strfnd
   CHARACTER(52) :: pthnam
   CHARACTER(80) :: ubuff
   CHARACTER(1), DIMENSION(6) :: uprmnm
   EXTERNAL bldfnm, chkint, getpth, wmsgtt
   !
   ! End of declarations
   !

   !  reads user specific parameters from TERM.DAT file,
   !  otherwise defaults, called only first time a parameter is
   !  requested

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  UPRMCT - count of user parameters
   !  UPARMS - values of user parameters

   !  + + + PARAMETERS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + EQUIVALENCE + + +
   EQUIVALENCE(apbuff, ubuff)

   !  + + + EXTERNALS + + +

   !  + + + FUNCTIONS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i6, i44, i64/6, 44, 64/

   INCLUDE 'FAIDEP.INC'
   !  + + + END SPECIFICATIONS + + +

   !  get valid parameter names
   aprmcl = 3
   aprmgp = 1
   Uprmct = 0
   init = 1
   WRITE(*, 99005)

   !  + + + OUTPUT FORMATS + + +
   99005 FORMAT(" setting default system parameter values")
   DO
      i = 64
      CALL wmsgtt(Messfl, aprmcl, aprmgp, init, i, apbuff, cont)
      init = 0
      Uprmct = Uprmct + 1

      IF (apbuff(13) == "C") THEN
         !        character type parameter
         READ(ubuff, 99002)(aprmnm(i, Uprmct), i = 1, i6), aprmty(Uprmct), apmin(Uprmct), &
               & Uparms(Uprmct), (apchvl(i, Uprmct), i = 1, 44)
         99002 FORMAT(5X, 6A1, 1X, a1, 1X, 2I5, 1X, 44A1)
      ELSE
         !        integer parameter
         READ(ubuff, 99001)(aprmnm(i, Uprmct), i = 1, i6), aprmty(Uprmct), Uparms(Uprmct), &
               & apmin(Uprmct), apmax(Uprmct)

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(5X, 6A1, 1X, a1, 1X, i10, 1X, 2I10)
      END IF
      IF (cont/=1) THEN

         apclen = Uprmct * i6

         !        try to open and read users TERM.DAT file
         utrmfl = 90
         !        first get path for file
         CALL getpth(aidpth, pthnam, pthlen)
         iflnam = "TERM.DAT"
         CALL bldfnm(pthlen, pthnam, iflnam, filnam)
         OPEN(UNIT = utrmfl, FILE=filnam, STATUS="OLD", ERR=100, IOSTAT=ios, BLANK="NULL")

         WRITE(*, 99006)
         99006 FORMAT(" reading users system parameters from TERM.DAT")
         DO
            !           get a user specified parameter value
            READ(utrmfl, 99003, END=99999) uprmnm, ubuff
            99003 FORMAT(6A1, 1X, a64)
            !           which parameter?
            uprmid = strfnd(apclen, aprmnm, i6, uprmnm)

            IF (uprmid == 0) THEN
               !              bad name on user file
               WRITE(*, 99007) uprmnm
               99007 FORMAT(" unknown system parameter name: ", 6A1)
            ELSE
               !              fix the index
               uprmid = 1 + uprmid / i6
               !              check the value
               IF (aprmty(uprmid)/="C") THEN
                  !                 type integer
                  READ(ubuff, 99004) uprmvl
                  99004 FORMAT(bn, i10)
                  CALL chkint(apmin(uprmid), apmax(uprmid), Uparms(uprmid), uprmvl, i)
                  IF (i == 0) THEN
                     !                    bad integer value
                     WRITE(*, 99009) uprmvl
                     99009 FORMAT(" incorrect integer parameter value: ", i10)
                     uprmvl = -999
                  END IF
                  !                 type character
               ELSE IF (lenstr(i64, apbuff) > 0) THEN
                  !                 check against valid values
                  i = lenstr(i44, apchvl(1, uprmid)) + apmin(uprmid)
                  uprmvl = strfnd(i, apchvl(1, uprmid), apmin(uprmid), apbuff)
                  IF (uprmvl == 0) THEN
                     !                    bad character value
                     WRITE(*, 99008)(apbuff(j), j = 1, apmin(uprmid))
                     99008 FORMAT(" incorrect character parameter value: ", 64A1)
                     uprmvl = -999
                  ELSE
                     !                    fix the value
                     uprmvl = 1 + uprmvl / apmin(uprmid)
                  END IF
               ELSE
                  !                 special case, name present means parm value of 1
                  uprmvl = 1
               END IF
               !           ok value, update default
               IF (uprmvl/=-999) Uparms(uprmid) = uprmvl
               !              end of user parameter file
            END IF
         END DO
      END IF
   END DO
   !  get here quickly on error of open of TERM.DAT, use defaults
   100 WRITE(*, 99010)
   99010 FORMAT(" optional TERM.DAT file not opened, using defaults")

   99999 END SUBROUTINE anprrd


SUBROUTINE glvini(Aprmgp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  initialize global values from message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Aprmgp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  APRMGP - Group containing global values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aprmcl, cont, flen, i, icnt, init, ipos, len
   CHARACTER(1), DIMENSION(64) :: buf1
   CHARACTER(64) :: buff
   CHARACTER(8) :: gloid
   INTEGER, DIMENSION(3) :: itmp, mult
   INTEGER, DIMENSION(64) :: ival
   CHARACTER(1), DIMENSION(512) :: strin1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(buff, buf1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gstglv, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  global valid values
   aprmcl = 3
   init = 1
   ipos = 0
   icnt = 0
   Loop_1_1: DO
      len = 64
      CALL wmsgtt(MESSFL, aprmcl, Aprmgp, init, len, buf1, cont)
      IF (init == 1) THEN
         !        header info
         READ(buff, 99001) gloid, flen, mult

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(a8, i4, 4X, 3I8)
         init = 0
      ELSE
         icnt = icnt + 1
         DO i = 1, flen
            ipos = ipos + 1
            strin1(ipos) = buff(i:i)
         END DO
         READ(buff, 99002) itmp
         99002 FORMAT(16X, 3I8)
         ival(icnt) = (itmp(1) * mult(1)) + (itmp(2) * mult(2)) + (itmp(3) * mult(3))
      END IF
      IF (cont/=1) THEN

         CALL gstglv(gloid, flen, ipos, strin1, icnt, ival)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE glvini
