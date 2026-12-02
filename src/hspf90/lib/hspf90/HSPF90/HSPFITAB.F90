SUBROUTINE itable(Tabno, Tabsub, Nvals, Uunits, Ival)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         kyst => crinv2_kyst, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg, &
         tabknd => crinv2_tabknd, &
         tabkst => crinv2_tabkst
   USE hspf_crintp_parameters, ONLY: maxttp
   USE hspf_interpreter_table_state, ONLY: &
         tabnam, &
         tabnm1, &
         optyp1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process information normally in table containing integer values

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tabno
   INTEGER, INTENT(IN) :: Tabsub
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(OUT), DIMENSION(Nvals) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TABNO  - table id number
   !     TABSUB - table subscript (occurance number)
   !     NVALS  - number of values in table
   !     UUNITS - system of units   1-english, 2-metric
   !     IVAL   - values from table

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP2 + + +

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   INTEGER, SAVE :: tabcod, wrncnt
   INTEGER, DIMENSION(4, MAXTTP), SAVE :: tabgrp

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(MXFLD) :: apos, flen, idef, imax, imin, scol
   CHARACTER(4) :: c4buf
   INTEGER :: clen, cnum, cont, cpos, errfg, headct, i, i0, ifld, initfg, iopt, ipos, j, key, &
         & keynd, keyst, lcol, ldef, lflds, llen, lmax, lmin, lvals, messu, msgfl, nflds, &
         & nmhdrw, nonblk, numrec, olen, omcode, retcod, sclu, sfld, sgrp, tclu
   INTEGER, DIMENSION(1) :: clnx
   CHARACTER(1), DIMENSION(MXFLD) :: ftyp
   CHARACTER(1), DIMENSION(78, 10) :: hdrbuf
   CHARACTER(1), DIMENSION(120, 4) :: headg
   CHARACTER(1), DIMENSION(80) :: inbuf1, obuf1
   CHARACTER(80) :: inbuff, obuff
   REAL, DIMENSION(MXFLD) :: rdef, rmax, rmin
   CHARACTER(1), DIMENSION(120) :: wrfmt

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(inbuf1, inbuff), (obuf1, obuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr, tabrec

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tabcod/0/
   DATA wrncnt/0/

   !  + + + EXTERNALS + + +
   EXTERNAL getuci, hdmes3, omsg, omstc, omsti, pmxtfc, pmxtft, wmsgtt, wmsgtx, zipi

   !     + + + HISTORY + + +
   !     7/2004 - pbd, check for valid integers, report error if not

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     file units needed
   messu = FIle(1)
   msgfl = FIle(15)

   i0 = 0
   sclu = 218

   IF (OUtlev > 3) THEN
      !       processing message
      WRITE(obuff, 99003) TAbnam(Tabno), Tabsub

      !     + + + OUTPUT FORMATS + + +
      99003 FORMAT(a12, i4)
      sgrp = 8
      cnum = 1
      clnx(1) = 16
      CALL pmxtfc(msgfl, messu, sclu, sgrp, cnum, clnx, obuf1)
   END IF
   iopt = 4
   CALL hdmes3(iopt, TAbnam(Tabno))

   !     get type of operation for this table
   omcode = OPntab(4, OPno)

   tclu = omcode + 120
   IF (omcode/=tabcod) THEN
      !       first read addresses for each table, english and metric
      tabcod = omcode
      sgrp = 1
      initfg = 1
      numrec = 0
      Loop_1_1: DO
         olen = 80
         CALL wmsgtt(msgfl, tclu, sgrp, initfg, olen, obuf1, cont)
         numrec = numrec + 1
         READ(obuff, 99002)(tabgrp(i, numrec), i = 1, 4)
         99002 FORMAT(22X, 4(4X, i3))
         initfg = 0
         !         loop back if more
         IF (cont/=1) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !     read info for this type of table from message file
   sgrp = tabgrp(Uunits, Tabno)
   !     write (99,*)'TCLU,SGRP',TCLU,SGRP
   CALL wmsgtx(msgfl, tclu, sgrp, nflds, scol, flen, ftyp, apos, imin, imax, idef, rmin, rmax, &
         & rdef, nmhdrw, hdrbuf, retcod)
   IF (flen(1) == 4) THEN
      !       1st two fields made smaller for editing in AIDE,
      !       adjust their widths and starting columns for all fields
      flen(1) = 5
      flen(2) = 5
      scol(2) = 6
      DO i = 3, nflds
         scol(i) = scol(i) + 2
      END DO
   ELSE IF (flen(1) == 8) THEN
      !       1st field made smaller for editing in AIDE,
      !       adjust its width and starting columns for all fields
      flen(1) = 10
      DO i = 2, nflds
         scol(i) = scol(i) + 2
      END DO
   END IF
   !     new style, first data from second field
   sfld = 2

   !     output heading and formats
   sgrp = tabgrp(Uunits + 2, Tabno)
   initfg = 1
   clen = 60
   CALL wmsgtt(msgfl, tclu, sgrp, initfg, clen, wrfmt, cont)
   headct = 0
   initfg = 0
   Loop_1_2: DO

      !       output header
      headct = headct + 1
      clen = 120
      CALL wmsgtt(msgfl, tclu, sgrp, initfg, clen, headg(1, headct), cont)
      IF ((cont/=1) .OR. (headct >= 4)) THEN

         IF (REsmfg == 0) THEN
            !       not in resume mode, set values to undefined
            i = -999
            CALL zipi(Nvals, i, Ival)
         END IF

         !     look for the record in ucifl which contains values to be processed
         j = KYst(Tabno) + Tabsub - 1
         keyst = TAbkst(j)
         keynd = TAbknd(j)

         key = -tabrec(keyst, keynd, TAbnm1(1, Tabno), Tabsub, OPtno, messu, msgfl, ECount)
         IF (key == 0) THEN
            !       no uci info info for this table
            inbuff = " "
            IF (OUtlev > 3) THEN
               !         indicate that fact
               sgrp = 4
               CALL pmxtft(msgfl, messu, sclu, sgrp)
            END IF
            IF (REsmfg == 1) THEN
               !         operating in resume mode, so existing values will be kept
               IF (OUtlev > 3) THEN
                  !           indicate that
                  sgrp = 5
                  CALL pmxtft(msgfl, messu, sclu, sgrp)
               END IF
               !         will use defaults
            ELSE IF (OUtlev > 3) THEN
               !           indicate that
               sgrp = 6
               CALL pmxtft(msgfl, messu, sclu, sgrp)
            END IF
         END IF

         !     loop to check values and use defaults as needed
         ipos = 0
         DO
            !     loop back here for mult records
            !         read data supplied by user from uci file
            IF (key/=0) CALL getuci(i0, key, inbuff)

            !       values from one record
            lvals = 0
            lflds = sfld - 1
            DO i = sfld, nflds
               IF (ftyp(i) == "I") THEN
                  !           integer value
                  lvals = lvals + 1
               ELSE IF (ftyp(i) == "C") THEN
                  !           character value
                  llen = flen(i)
                  clen = llen / 4
                  !             extra characters
                  IF (mod(llen, 4) > 0) clen = clen + 1
                  lvals = lvals + clen
               END IF
               !           this field needed
               IF (ipos + lvals <= Nvals) lflds = lflds + 1
            END DO

            DO ifld = sfld, lflds
               !         stuff for this field
               lcol = scol(ifld)
               llen = flen(ifld)
               lmin = imin(apos(ifld))
               lmax = imax(apos(ifld))
               ldef = idef(apos(ifld))

               IF (ftyp(ifld) == "I") THEN
                  !           integer field
                  ipos = ipos + 1
                  i = lenstr(llen, inbuf1(lcol))
                  IF (i <= 0) THEN
                     !             supply default value
                     Ival(ipos) = ldef
                  ELSE
                     !             make sure string converts to valid integer
                     errfg = 0
                     IF (i >= 3) THEN
                        nonblk = 0
                        DO j = 1, i - 1
                           IF (inbuf1(lcol + j - 1)/=" ") THEN
                              nonblk = j
                           ELSE IF (nonblk > 0) THEN
                              errfg = 2
                           END IF
                        END DO
                     END IF

                     IF (errfg == 2) THEN
                        !               warning, cant have blank between 2 non-blank chars
                        j = 6
                        CALL omstc(j, OPtyp1)
                        CALL omsti(OPtno)
                        j = 12
                        CALL omstc(j, TAbnm1(1, Tabno))
                        CALL omsti(Tabsub)
                        CALL omsti(ifld - 1)
                        j = 5
                        CALL omstc(j, inbuf1(lcol))
                        sgrp = 13
                        CALL omsg(messu, msgfl, sclu, sgrp, wrncnt)
                     END IF

                     !             get integer value from user input
                     Ival(ipos) = chrint(i, inbuf1(lcol))

                     !             check for range
                     IF (lmin/=-999) THEN
                        !               check against minimum
                        !                 less than min allowed
                        IF (Ival(ipos) < lmin) errfg = 1
                     END IF

                     IF (lmax/=-999) THEN
                        !               check against maximum
                        !                 greated than max allowed
                        IF (Ival(ipos) > lmax) errfg = 1
                     END IF

                     IF ((errfg == 1) .AND. (Ival(ipos) == 0) .AND. (ldef/=-999)) THEN
                        !               value was zero, which is out of range - use default
                        Ival(ipos) = ldef
                        errfg = 0
                     END IF

                     IF (errfg == 1) THEN
                        !               error - outside of valid range
                        i = 6
                        CALL omstc(i, OPtyp1)
                        CALL omsti(OPtno)
                        i = 12
                        CALL omstc(i, TAbnm1(1, Tabno))
                        CALL omsti(Tabsub)
                        CALL omsti(ifld - 1)
                        CALL omsti(Ival(ipos))
                        CALL omsti(lmin)
                        CALL omsti(lmax)
                        CALL omsti(ldef)
                        sgrp = 1
                        CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                        !               set to default value
                        Ival(ipos) = ldef
                     END IF
                  END IF
               ELSE
                  !           character field, default may apply to many fields
                  clen = llen / 4
                  !             extra characters
                  IF (mod(llen, 4) > 0) clen = clen + 1
                  IF ((REsmfg == 0) .OR. (key/=0)) THEN
                     !             get the characters
                     DO j = 1, clen
                        !               put character values into buffer
                        cpos = lcol + 4 * (j - 1)
                        c4buf = inbuff(cpos:cpos + 3)
                        ipos = ipos + 1
                        READ(c4buf, 99001) Ival(ipos)

                        !     + + + INPUT FORMATS + + +
                        99001 FORMAT(a4)
                     END DO
                  END IF
               END IF

               IF ((errfg == 0) .AND. (Ival(ipos) == -999)) THEN
                  !           need default but none available
                  i = 6
                  CALL omstc(i, OPtyp1)
                  CALL omsti(OPtno)
                  i = 12
                  CALL omstc(i, TAbnm1(1, Tabno))
                  CALL omsti(Tabsub)
                  CALL omsti(ifld - 1)
                  sgrp = 2
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               END IF

               !       end of loop on fields
            END DO

            !     end of loop on multiple lines
            IF (ipos >= Nvals) THEN

               IF (OUtlev > 2) THEN
                  !       report values that were read in, supplied by default, or re-used
                  WRITE(messu, 99004)
                  99004 FORMAT(" ")
                  clen = 120
                  DO i = 1, headct
                     WRITE(messu, 99005)(headg(j, i), j = 1, lenstr(clen, headg(1, i)))
                     99005 FORMAT(" ", 120A1)
                  END DO
                  WRITE(messu, wrfmt) Ival
               END IF

               IF (OUtlev > 3) THEN
                  !       done table message
                  sgrp = 7
                  CALL pmxtft(msgfl, messu, sclu, sgrp)
               END IF
               EXIT Loop_1_2
            END IF
         END DO
      END IF
   END DO Loop_1_2

END SUBROUTINE itable


SUBROUTINE rtable(Tabno, Tabsub, Nvals, Uunits, Rval)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         kyst => crinv2_kyst, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg, &
         tabknd => crinv2_tabknd, &
         tabkst => crinv2_tabkst
   USE hspf_crintp_parameters, ONLY: maxttp
   USE hspf_interpreter_table_state, ONLY: &
         tabnam, &
         tabnm1, &
         optyp1
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXCNV = 100

   !  + + + PURPOSE + + +
   !     Process information normally in table containing real values

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tabno
   INTEGER, INTENT(IN) :: Tabsub
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(OUT), DIMENSION(Nvals) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TABNO  - table id number
   !     TABSUB - table subscript (occurance number)
   !     NVALS  - number of values in table
   !     UUNITS - system of units   1-english, 2-metric
   !     RVAL   - values from table

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP2 + + +

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   REAL, DIMENSION(MXCNV), SAVE :: cnvadd, cnvmlt
   INTEGER, SAVE :: cnvcnt
   INTEGER, DIMENSION(MXCNV), SAVE :: cnvfld, cnvtab
   INTEGER, SAVE :: cnvtyp, tabcod, wrncnt
   INTEGER, DIMENSION(4, MAXTTP), SAVE :: tabgrp

   !  + + + LOCAL VARIABLES + + +
   REAL, DIMENSION(MXFLD) :: add, mult, rdef, rmax, rmin
   INTEGER, DIMENSION(MXFLD) :: apos, flen, idef, imax, imin, scol
   CHARACTER(4) :: c4buf
   INTEGER :: clen, cnum, cont, cpos, deffg, epos, errfg, ewid, headct, i, i0, i10, ifld, initfg, &
         & iopt, ipos, j, key, keynd, keyst, lcol, lflds, llen, lvals, messu, msgfl, nflds, &
         & nmhdrw, nonblk, numrec, olen, omcode, retcod, sclu, sfld, sgrp, tclu, valset
   INTEGER, DIMENSION(1) :: clnx
   CHARACTER(1), DIMENSION(132) :: ebuf1
   CHARACTER(132) :: ebuff
   CHARACTER(1), DIMENSION(MXFLD) :: ftyp
   CHARACTER(1), DIMENSION(78, 10) :: hdrbuf
   CHARACTER(1), DIMENSION(120, 4) :: headg
   CHARACTER(1), DIMENSION(80) :: inbuf1, obuf1
   CHARACTER(80) :: inbuff, obuff
   REAL :: l999, ldef, lmax, lmin, rtmp
   CHARACTER(1), DIMENSION(120) :: wrfmt

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(inbuf1, inbuff), (obuff, obuf1), (ebuf1, ebuff)

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: lenstr, tabrec

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnvtyp/0/
   DATA tabcod/0/
   DATA wrncnt/0/

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, getuci, getvec, hdmes3, omsg, omstc, omsti, omstr, pmxtfc, pmxtft, rhtstr, &
         & wmsgtt, wmsgtx, zipr

   !     + + + HISTORY + + +
   !     7/2004 - pbd, add write of values as interpreted
   !     7/2004 - pbd, check for valid reals, report error if not

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     file units needed
   messu = FIle(1)
   msgfl = FIle(15)

   i0 = 0
   i10 = 10
   sclu = 218

   IF (OUtlev > 3) THEN
      !       processing message
      WRITE(obuff, 99004) TAbnam(Tabno), Tabsub

      !     + + + OUTPUT FORMATS + + +
      99004 FORMAT(a12, i4)
      sgrp = 8
      cnum = 1
      clnx(1) = 16
      CALL pmxtfc(msgfl, messu, sclu, sgrp, cnum, clnx, obuf1)
   END IF
   iopt = 4
   CALL hdmes3(iopt, TAbnam(Tabno))

   !     get type of operation for this table
   omcode = OPntab(4, OPno)

   tclu = omcode + 120
   IF (omcode/=tabcod) THEN
      !       first read addresses for each table, english and metric
      tabcod = omcode
      sgrp = 1
      initfg = 1
      numrec = 0
      Loop_1_1: DO
         olen = 80
         CALL wmsgtt(msgfl, tclu, sgrp, initfg, olen, obuf1, cont)
         numrec = numrec + 1
         READ(obuff, 99003)(tabgrp(i, numrec), i = 1, 4)
         99003 FORMAT(22X, 4(4X, i3))
         initfg = 0
         !         loop back if more
         IF (cont/=1) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF ((omcode <= 3) .AND. (omcode/=cnvtyp)) THEN
      !       may need to change to internal units with PERLND,IMPLND,RCHRES
      !       get info about what needs changes
      sgrp = 71
      initfg = 1
      cnvcnt = 0
      cnvtyp = omcode
      Loop_1_2: DO
         olen = 80
         CALL wmsgtt(msgfl, tclu, sgrp, initfg, olen, inbuf1, cont)
         cnvcnt = cnvcnt + 1
         READ(inbuff, 99002) cnvtab(cnvcnt), cnvfld(cnvcnt), cnvadd(cnvcnt), cnvmlt(cnvcnt)
         99002 FORMAT(2I3, 2F10.0)
         initfg = 0
         !         loop back if more
         IF (cont/=1) EXIT Loop_1_2
      END DO Loop_1_2
   END IF
   !     default add and mult
   rtmp = 0.0
   CALL zipr(Nvals, rtmp, add)
   rtmp = 1.0
   CALL zipr(Nvals, rtmp, mult)
   !     adjust as needed
   DO i = 1, cnvcnt
      IF (cnvtab(i) == tabgrp(Uunits, Tabno)) THEN
         !         conversion applies to this table
         IF (cnvfld(i) == 0) THEN
            !           all fields
            CALL zipr(Nvals, cnvadd(i), add)
            CALL zipr(Nvals, cnvmlt(i), mult)
         ELSE
            !           single field
            add(cnvfld(i)) = cnvadd(i)
            mult(cnvfld(i)) = cnvmlt(i)
         END IF
      END IF
   END DO

   !     constant for no min, max, or default
   l999 = 999.0

   !     read info for this type of table from message file
   sgrp = tabgrp(Uunits, Tabno)
   !     write (99,*)'TCLU,SGRP',TCLU,SGRP
   CALL wmsgtx(msgfl, tclu, sgrp, nflds, scol, flen, ftyp, apos, imin, imax, idef, rmin, rmax, &
         & rdef, nmhdrw, hdrbuf, retcod)
   IF (flen(1) == 4) THEN
      !       1st two fields made smaller for editing in AIDE,
      !       adjust their widths and starting columns for all fields
      flen(1) = 5
      flen(2) = 5
      scol(2) = 6
      DO i = 3, nflds
         scol(i) = scol(i) + 2
      END DO
   ELSE IF (flen(1) == 8) THEN
      !       1st field made smaller for editing in AIDE,
      !       adjust its width and starting columns for all fields
      flen(1) = 10
      DO i = 2, nflds
         scol(i) = scol(i) + 2
      END DO
   END IF
   !     new style, first data from second field
   sfld = 2

   !     output heading and formats
   sgrp = tabgrp(Uunits + 2, Tabno)
   initfg = 1
   clen = 60
   CALL wmsgtt(msgfl, tclu, sgrp, initfg, clen, wrfmt, cont)
   headct = 0
   initfg = 0
   Loop_1_3: DO

      !       output header
      headct = headct + 1
      clen = 120
      CALL wmsgtt(msgfl, tclu, sgrp, initfg, clen, headg(1, headct), cont)
      IF ((cont/=1) .OR. (headct >= 4)) THEN

         IF (REsmfg == 0) THEN
            !       not in resume mode, set values to undefined
            rtmp = -999.0
            CALL zipr(Nvals, rtmp, Rval)
         END IF

         !     look for the record in ucifl which contains values to be processed
         j = KYst(Tabno) + Tabsub - 1
         keyst = TAbkst(j)
         keynd = TAbknd(j)

         key = -tabrec(keyst, keynd, TAbnm1(1, Tabno), Tabsub, OPtno, messu, msgfl, ECount)
         IF (key == 0) THEN
            !       no uci info info for this table
            inbuff = " "
            IF (OUtlev > 3) THEN
               !         indicate that fact
               sgrp = 4
               CALL pmxtft(msgfl, messu, sclu, sgrp)
            END IF
            IF (REsmfg == 1) THEN
               !         operating in resume mode, so existing values will be kept
               IF (OUtlev > 3) THEN
                  !           indicate that
                  sgrp = 5
                  CALL pmxtft(msgfl, messu, sclu, sgrp)
               END IF
               !         will use defaults
            ELSE IF (OUtlev > 3) THEN
               !           indicate that
               sgrp = 6
               CALL pmxtft(msgfl, messu, sclu, sgrp)
            END IF
         END IF

         IF (OUtlev > 2) THEN
            !       write header to echo file
            WRITE(messu, 99005)
            99005 FORMAT(" ")
            clen = 120
            DO i = 1, headct
               WRITE(messu, 99006)(headg(j, i), j = 1, lenstr(clen, headg(1, i)))
               99006 FORMAT(" ", 120A1)
            END DO
         END IF

         !     loop to check values and use defaults as needed
         ipos = 0
         epos = 1
         ebuff = " "
         DO

            !     loop back here for mult records
            !         read data supplied by user from uci file
            IF (key/=0) CALL getuci(i0, key, inbuff)

            IF (FIle(7) > 0) THEN
               !         pest supplemental file in use, see if this record needs updating
               CALL getvec(messu, msgfl, Nvals, ipos, OUtlev, inbuff, Rval, ECount, valset)
            ELSE
               !         no pest supplemental file in use
               valset = 0
            END IF

            !       values from one record
            lvals = 0
            lflds = sfld - 1
            DO i = sfld, nflds
               IF (ftyp(i) == "R") THEN
                  !           real value
                  lvals = lvals + 1
               ELSE IF (ftyp(i) == "C") THEN
                  !           character value
                  llen = flen(i)
                  clen = llen / 4
                  !             extra characters
                  IF (mod(llen, 4) > 0) clen = clen + 1
                  lvals = lvals + clen
               END IF
               !           this field needed
               IF (ipos + lvals <= Nvals) lflds = lflds + 1
            END DO

            DO ifld = sfld, lflds
               !         stuff for this field
               lcol = scol(ifld)
               llen = flen(ifld)
               lmin = rmin(apos(ifld))
               lmax = rmax(apos(ifld))
               ldef = rdef(apos(ifld))
               !         field default flag
               deffg = 0

               IF (ftyp(ifld) == "R") THEN
                  !           real field
                  ipos = ipos + 1
                  i = lenstr(llen, inbuf1(lcol))
                  IF (i > 0) THEN
                     !             make sure string converts to valid real number
                     errfg = 0
                     IF (i >= 3) THEN
                        nonblk = 0
                        DO j = 1, i - 1
                           IF (inbuf1(lcol + j - 1)/=" ") THEN
                              nonblk = j
                           ELSE IF (nonblk > 0) THEN
                              errfg = 2
                           END IF
                        END DO
                     END IF

                     IF (errfg == 2) THEN
                        !               warning, cant have blank between 2 non-blank chars
                        j = 6
                        CALL omstc(j, OPtyp1)
                        CALL omsti(OPtno)
                        j = 12
                        CALL omstc(j, TAbnm1(1, Tabno))
                        CALL omsti(Tabsub)
                        CALL omsti(ifld - 1)
                        j = 10
                        CALL omstc(j, inbuf1(lcol))
                        sgrp = 14
                        CALL omsg(messu, msgfl, sclu, sgrp, wrncnt)
                     END IF

                     !               get real value from user input
                     IF (valset == 0) Rval(ipos) = chrdec(i, inbuf1(lcol))

                     !             check for range
                     IF (abs(lmin + l999) > 1.0E-5) THEN
                        !               check against minimum with slack
                        !                 less than min allowed
                        IF (Rval(ipos) < (lmin * 0.99999)) errfg = 1
                     END IF

                     IF (abs(lmax + l999) > 1.0E-5) THEN
                        !               check against maximum with slack
                        !                 greated than max allowed
                        IF (Rval(ipos) > (lmax * 1.00001)) errfg = 1
                     END IF

                     IF ((errfg == 1) .AND. (abs(Rval(ipos)) < 1.0E-30) .AND. (abs(ldef + l999) > &
                           1.0E-5) &
                           & ) THEN
                        !               value was zero, which is out of range - use default
                        Rval(ipos) = ldef
                        deffg = 1
                        errfg = 0
                     END IF

                     IF (errfg == 1) THEN
                        !               error - outside of valid range
                        i = 6
                        CALL omstc(i, OPtyp1)
                        CALL omsti(OPtno)
                        i = 12
                        CALL omstc(i, TAbnm1(1, Tabno))
                        CALL omsti(Tabsub)
                        CALL omsti(ifld - 1)
                        CALL omstr(Rval(ipos))
                        CALL omstr(lmin)
                        CALL omstr(lmax)
                        CALL omstr(ldef)
                        sgrp = 3
                        CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                        !               set to default value
                        Rval(ipos) = ldef
                        deffg = 1
                     END IF
                  ELSE IF (valset == 0) THEN
                     !               supply default value
                     Rval(ipos) = ldef
                     deffg = 1
                  END IF

                  !           handle echo buffer
                  ewid = 10
                  IF (deffg == 0 .AND. valset == 0) THEN
                     !             copy user's input
                     CALL copyc(llen, inbuf1(lcol), ebuf1(epos))
                  ELSE
                     !             write default or pest update value
                     WRITE(ebuff(epos:epos + ewid - 1), 99007) Rval(ipos)
                     99007 FORMAT(1PG10.3)
                  END IF
                  !           right justify in field of width EWID
                  CALL rhtstr(ewid, ebuf1(epos))
                  epos = epos + ewid
               ELSE
                  !           character field, default may apply to many fields
                  clen = llen / 4
                  !             extra characters
                  IF (mod(llen, 4) > 0) clen = clen + 1
                  IF ((REsmfg == 0) .OR. (key/=0)) THEN
                     !             pad out to a multiple of ten spaces
                     ewid = clen * 4 - 1
                     epos = epos + 10 - mod(ewid, i10) - 1
                     !             get the characters
                     ewid = 4
                     DO j = 1, clen
                        !               put character values into buffer
                        cpos = lcol + 4 * (j - 1)
                        c4buf = inbuff(cpos:cpos + 3)
                        ipos = ipos + 1
                        READ(c4buf, 99001) Rval(ipos)

                        !     + + + INPUT FORMATS + + +
                        99001 FORMAT(a4)
                        !               copy into echo buffer
                        CALL copyc(ewid, c4buf, ebuf1(epos))
                        epos = epos + ewid

                        !               check if echo buffer is full
                        IF (epos >= 123) THEN
                           !                 full buffer and more to come - write and reset
                           WRITE(messu, 99008)(ebuf1(i), i = 1, epos - 1)
                           ebuff = " "
                           epos = 1
                        END IF
                     END DO
                  END IF
               END IF

               IF ((errfg == 0) .AND. (abs(Rval(ipos) + l999) <= 1.0E-5)) THEN
                  !           need default but none available
                  i = 6
                  CALL omstc(i, OPtyp1)
                  CALL omsti(OPtno)
                  i = 12
                  CALL omstc(i, TAbnm1(1, Tabno))
                  CALL omsti(Tabsub)
                  CALL omsti(ifld - 1)
                  sgrp = 2
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               END IF

               !         check if echo buffer is full
               !          IF ( (EPOS .GE. 123) .AND. (IFLD .LT. LFLDS) ) THEN
               !            the above line caused problems with dw conduit tables
               IF (epos >= 123) THEN
                  !           full buffer and more to come - write and reset
                  WRITE(messu, 99008)(ebuf1(i), i = 1, epos - 1)
                  ebuff = " "
                  epos = 1
               END IF

               !       end of loop on fields
            END DO

            !     end of loop on multiple lines
            IF (ipos >= Nvals) THEN

               IF (OUtlev > 2) THEN
                  !       report values that were read in, supplied by default, or re-used
                  WRITE(messu, 99008)(ebuf1(i), i = 1, epos - 1)
                  !         also report in interpreted form
                  IF (OUtlev > 4) WRITE(messu, wrfmt) Rval
               END IF

               !     adjust if needed
               DO i = 1, Nvals
                  !         convert field
                  IF ((add(i)/=0.0) .OR. (mult(i)/=1.0)) Rval(i) = (Rval(i) + add(i)) * mult(i)
               END DO

               IF (OUtlev > 3) THEN
                  !       done table message
                  sgrp = 7
                  CALL pmxtft(msgfl, messu, sclu, sgrp)
               END IF
               EXIT Loop_1_3
            END IF
         END DO
      END IF
   END DO Loop_1_3
   99008 FORMAT(1X, 132A1)

END SUBROUTINE rtable


SUBROUTINE mdatbl(Mdatno, Mthval, Retcod)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv1_ecount, &
         file => crinv1_file, &
         mdtinx => crinv1_mdtinx, &
         nmdats => crinv1_nmdats, &
         outlev => crinv1_outlev
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process an MONTH-DATA table referred to in an input module.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mdatno
   REAL, INTENT(INOUT), DIMENSION(12) :: Mthval
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MDATNO - month-data table number
   !     MTHVAL - month-data table stored as a scalar
   !     RETCOD - return code

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i0, key, keynd, keyst, messu, msgfl, no, sclu, sgrp
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ucibf, ucibf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getuci, omsg, omstc, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0

   messu = FIle(1)
   msgfl = FIle(15)

   sclu = 218

   Retcod = 0

   IF (OUtlev > 3) THEN
      !       processing message
      WRITE(messu, 99002) Mdatno

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(/, " PROCESSING MONTH-DATA NO. ", i3)
   END IF

   !     check that the reference is valid
   no = valno(NMdats, MDtinx, Mdatno)
   IF (no == 0) THEN
      !       error - month-data table referred to not found in month-data table index
      CALL omsti(Mdatno)
      sgrp = 10
      CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      Retcod = 1
   ELSE
      !       month-data table found - process it
      keyst = MDtinx(no, 2)
      keynd = MDtinx(no, 3)
      !         dump month-data table records
      IF (OUtlev > 5) CALL dumper(keyst, keynd, messu)

      !       get past the month-data table heading
      key = keyst
      CALL getuci(i0, key, ucibf)
      READ(ucibf, 99001, ERR=50) Mthval

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(12F6.0)
      GOTO 100
      !         error - invalid numeric input
      50 CALL omsti(Mdatno)
      i = 72
      CALL omstc(i, ucibf1)
      sgrp = 12
      CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      Retcod = 2

      100 IF (Retcod == 0) THEN
         !         check for negative values
         DO i = 1, 12
            IF (Mthval(i) < 0.0) THEN
               !             error - month-data table cannot contain negative values
               CALL omsti(Mdatno)
               CALL omsti(i)
               CALL omstr(Mthval(i))
               sgrp = 11
               CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               Retcod = 2
               Mthval(i) = 0.0
            END IF
         END DO
      END IF
   END IF

   IF (OUtlev > 3) THEN
      WRITE(messu, 99003) Mdatno
      99003 FORMAT(/, " FINISHED PROCESSING MONTH-DATA NO. ", i3)
   END IF

END SUBROUTINE mdatbl
