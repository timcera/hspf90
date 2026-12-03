SUBROUTINE seqds(Msgfl, Messu, Memn, Memsb, Syst, Gapst, Volno, Ukeyst, Ukeynd, Mxtstb, Num, Delt, &
      Unt, Nts, Gapcd, Tabl, Tablr)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         fmtinf => crinv3_fmtinf, &
         outlev => crinv3_outlev
   USE hspf_run_interpreter_character_state, ONLY: fmtkw1, &
         gapkw1, &
         syskw1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a reference to a time series in a sequential file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   CHARACTER(6), INTENT(IN) :: Memn
   INTEGER, INTENT(IN) :: Memsb
   CHARACTER(4), INTENT(IN) :: Syst
   CHARACTER(4), INTENT(IN) :: Gapst
   INTEGER, INTENT(IN) :: Volno
   INTEGER, INTENT(IN) :: Ukeyst
   INTEGER, INTENT(IN) :: Ukeynd
   INTEGER, INTENT(IN) :: Mxtstb
   INTEGER, INTENT(OUT) :: Num
   INTEGER, INTENT(OUT) :: Delt
   INTEGER, INTENT(OUT) :: Unt
   INTEGER, INTENT(INOUT) :: Nts
   INTEGER, INTENT(INOUT) :: Gapcd
   INTEGER, INTENT(INOUT), DIMENSION(10, Mxtstb) :: Tabl
   REAL, INTENT(INOUT), DIMENSION(10, Mxtstb) :: Tablr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - fortran unit number of HSPF message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MEMN   - ???
   !     MEMSB  - ???
   !     SYST   - ???
   !     GAPST  - ???
   !     VOLNO  - ???
   !     UKEYST - ???
   !     UKEYND - ???
   !     MXTSTB - ???
   !     NUM    - ???
   !     DELT   - simulation time interval in minutes
   !     UNT    - ???
   !     NTS    - ???
   !     GAPCD  - ???
   !     TABL   - ???
   !     TABLR  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: blnk
   CHARACTER(6) :: chstr
   CHARACTER(1), DIMENSION(6) :: chstr1
   INTEGER :: class, fmtcod, i0, i2, i4, i6, k, rec, sclu, sfrec, sgrp
   CHARACTER(80) :: ucibf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getuci, hsckfl, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 214

   blnk = "    "
   i0 = 0
   i2 = 2
   i4 = 4
   i6 = 6
   IF (OUtlev > 6) THEN
      WRITE(Messu, 99003)

      !     + + + OUTPUT FORMATS + + +
      99003 FORMAT(" BEGIN CHECKING/EXPANDING A SEQUENTIAL FILE REFERENCE")
   END IF

   Nts = 0
   IF (Volno >= 14) THEN
      !       unit number for the file is valid.

      !       check output file - if not open,
      !       then open it with a standard name
      CALL hsckfl(Volno)

      !       look up format class.
      chstr = Memn
      class = chkstr(i6, i6, chstr1, FMtkw1)

      IF (class == 0) THEN
         !         error-invalid format class.
         CALL omsti(Volno)
         chstr = Memn
         CALL omstc(i6, chstr1)
         sgrp = 1
         CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
      ELSE
         !         check for user supplied format
         IF (Memsb/=0) THEN
            !           make sure format is really in the sformats block
            sfrec = 0
            !           see if block is present
            IF (Ukeyst > 0) THEN
               rec = Ukeyst
               Loop_1_1: DO
                  CALL getuci(i0, rec, ucibf)
                  IF (rec/=Ukeynd) THEN
                     !                 check this format code
                     READ(ucibf, 99001, ERR=2) fmtcod

                     !     + + + INPUT FORMATS + + +
                     99001 FORMAT(i4)
                     GOTO 4
                     !                   error - invalid numeric input
                     2 chstr(1:4) = ucibf(1:4)
                     CALL omstc(i4, chstr1)
                     sgrp = 6
                     CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                     fmtcod = -999
                     !                   a match
                     4 IF (fmtcod == Memsb) sfrec = rec
                  END IF
                  IF (sfrec/=0 .OR. rec == Ukeynd) EXIT Loop_1_1
               END DO Loop_1_1
            END IF

            IF (sfrec == 0) THEN
               !             error-format not found in formats block or no formats block
               CALL omsti(Volno)
               sgrp = 2
               CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
            END IF
         ELSE
            !           take the default for the format.
            sfrec = 0
         END IF
         !         check for gap value
         IF (Gapst == blnk) THEN
            !           default to gap value of zero
            Gapcd = 0
         ELSE
            chstr(1:4) = Gapst
            Gapcd = chkstr(i4, i2, chstr1, GApkw1)
            IF (Gapcd == 0) THEN
               !             error-invalid gap value requested. zero assumed.
               CALL omsti(Volno)
               sgrp = 3
               CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
            ELSE
               Gapcd = Gapcd - 1
            END IF
         END IF

         !         check for user supplied units.
         chstr(1:4) = Syst
         Unt = chkstr(i4, i2, chstr1, SYskw1)

         !           blank - default to english
         IF (Syst == blnk) Unt = 1
         IF (Unt == 0) THEN
            !           error-invalid source units given.
            CALL omsti(Volno)
            CALL omstc(i4, chstr1)
            sgrp = 4
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
         ELSE
            Nts = 1
            Num = -Volno
            Delt = FMtinf(1, class)
            Tabl(6, Nts) = FMtinf(2, class)

            READ(Memn, 99002)(Tabl(k, Nts), k = 1, 2)
            99002 FORMAT(a4, a2)
            Tabl(3, Nts) = class
            Tabl(4, Nts) = sfrec
            Tabl(5, Nts) = 0
            Tablr(8, Nts) = 0.0
            Tablr(9, Nts) = 1.0
         END IF
      END IF
   ELSE
      !       error-invalid unit number. unit number for sequential files
      !       must be >= 14.
      CALL omsti(Volno)
      sgrp = 5
      CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
   END IF

   IF (OUtlev > 6) THEN
      WRITE(Messu, 99004)
      99004 FORMAT(" END CHECKING/EXPANDING A SEQUENTIAL FILE REFERENCE")
   END IF

END SUBROUTINE seqds
