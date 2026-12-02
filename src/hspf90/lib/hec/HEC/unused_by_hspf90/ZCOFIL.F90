!     SUBROUTINE ZCOFI6 (IFTOLD, IFTNEW, IARRAY, KARRAY, IBUFF, KBUFF,

!    * LRCDEL, LRETAG)

SUBROUTINE zcofil(Iftold, Iftnew, Iarray, Karray, Ibuff, Kbuff, Lrcdel, Lretag)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdsscz_state
   USE hec_zdssiz_state
   USE hec_zdsslz_state
   USE hec_zdssmz_state
   USE hec_zdssnz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Karray
   INTEGER, INTENT(INOUT) :: Kbuff
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Iftold
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iftnew
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Karray) :: Iarray
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Kbuff) :: Ibuff
   LOGICAL, INTENT(INOUT) :: Lrcdel
   LOGICAL, INTENT(INOUT) :: Lretag
   !
   ! Local variable declarations
   !
   CHARACTER(85) :: cpath
   INTEGER :: i, ibeg, ip, isize, ist, iw, iwrd, j, jdata, jhead, n, nchead, ndata, nihead, nlen, &
         & npath, ntot, nuhead
   INTEGER(KIND=INT32) :: iadd, ichadd, idadd, iihadd, irec, iuhadd, nrecs
   INTEGER(KIND=INT32), DIMENSION(30) :: infoco
   LOGICAL :: lfound, lprot2
   EXTERNAL chrwt, holchr, zcatfi, zcheck, zcorec, zgetad, zgetrw, zgtrec, zmultu, znwrit, zowrit, &
         & zptrec
   !
   ! End of declarations
   !

   !     Z-Copy-File.
   !     Copies all records in file opened with IFTNEW into
   !     file opened with IFTOLD.
   !     Records that have been deleted (but have not yet been
   !     squeezed out) may be restored by setting LRCDEL to true.
   !     New tags will be generated if LRETAG is set to true.

   !     ZCOFIL copies via a brute-force approach;  Thus it
   !     will copy all vaild data from a damaged file
   !     (restoring it as best as possible).

   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFTNEW(*), IFTOLD(*), IBUFF(KBUFF), INFOCO(30)

   !     INTEGER IFTNEW(*), IFTOLD(*), IBUFF(KBUFF), INFOCO(30)
   !     INTEGER*6 IADD, IIHADD, ICHADD, IUHADD, IDADD, IARRAY(KARRAY)
   !     INTEGER IARRAY(KARRAY)
   !     CHARACTER CV*4  !TEMPORARY - REMOVE JUNE 1991 *********

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSNZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Iftold(KUnit)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZCOFIL;  Unit:", i4)

   !     Make Sure that we have enough space to work with
   IF ((Karray < NBSIZE) .OR. (Kbuff < NBSIZE)) THEN

      WRITE(MUnit, 99002) Karray, Kbuff, NBSIZE
      99002 FORMAT(/, " ----- DSS --- ZCOFIL:  ERROR;  Buffer size(s) not", &
            &" Large enough to copy file", /, " Sizes provided:", 2I8, ";   Size Required:", i5, &
            & /)

      !     Make sure that we are copying the same version
   ELSE IF ((Iftold(1)/=6) .OR. (Iftnew(1)/=6)) THEN

      WRITE(MUnit, 99003) Iftold(1), Iftnew(1)
      99003 FORMAT(/, " ----- DSS --- ZCOFIL:  ERROR;  DSS File(s) not", " Version 6.", /, &
            & " Versions:", 2I8, /)
   ELSE
      lprot2 = LProtc
      LCofil = .TRUE.

      !     Are we in a read only state?
      IF (Iftnew(KReado) == 1) THEN

         IF (MLevel >= 1) WRITE(MUnit, 99004)
         99004 FORMAT(/" -----DSS---ZCOFIL:  ERROR;  File has Read Access Only")
      ELSE

         !     Print any squeeze status message
         !     IF (LSQSTA) CALL CHRWT (MUNIT, CHAR(13)//CHAR(10)//'  0% Complete'
         !    * // CHAR(13), 16)
         !     IF (LSQSTA) CALL CHRWT (MUNIT, '  0% Complete' // CHAR(13), 14)

         !     Get the number of physical records in file (not data recs)
         iadd = Iftold(KFsize) - 1
         CALL zgetrw(iadd, nrecs, iw)

         DO irec = 1, nrecs

            !     Should the status (% complete) be printed
            IF (LSqsta) THEN
               !     N = MOD (IREC,10)
               !     N = MOD (IREC,40)
               IF (n == 0) THEN
                  ip = ((irec - 1) * 100) / nrecs
                  WRITE(cpath(1:13), 99005) ip
                  99005 FORMAT(i3, "% Complete")
                  CALL chrwt(MUnit, cpath(1:13) // char(13), 14)
               END IF
            END IF

            !     Read physical record IREC from file
            CALL zgetad(iadd, irec, 1)
            CALL zgtrec(Iftold, Iarray, NBSIZE, iadd, .FALSE.)

            !     Did we hit end of file?
            IF (iadd < 0) THEN
               WRITE(MUnit, 99006) irec
               99006 FORMAT(//, " **** Caution:  Reached End of File at Physical", " Record:", i8, &
                     /, &
                     &" **** Probable Incomplete File Copy", /)
               GOTO 100
            END IF

            !     Search through this record, looking for pathname flags

            DO iwrd = 1, NBSIZE

               IF (Iarray(iwrd) == NPflag) THEN

                  !     Found a flag - Get the first three words of the information
                  !     block to see if this indeed is the start of a data record
                  CALL zgetad(iadd, irec, iwrd)
                  CALL zgtrec(Iftold, INfo, 3, iadd, .FALSE.)

                  IF (MLevel >= 10) WRITE(MUnit, 99007) iadd, INfo(KIstat), INfo(KInpat)
                  99007 FORMAT(t5, "Found a INFO Flag at address", i13, /, t5, "Status:", i5, &
                        &";  Pathname Length:", i5)
                  !     Is this an undelete of a renamed or deleted record?
                  IF ((INfo(KIstat) == 2) .AND. (Lrcdel)) INfo(KIstat) = 1
                  !     Check for a valid status flag (1)
                  IF (INfo(KIstat) == 1) THEN
                     !     Check for a valid pathname length
                     npath = INfo(KInpat)
                     IF ((npath > 0) .AND. (npath <= 80)) THEN

                        !     Passed, therefore a valid record - Get the full information block
                        NPpwrd = (npath - 1) / NCpw + 1
                        NPmwrd = (npath - 1) / NCmw + 1
                        CALL zgtrec(Iftold, INfo, NInfo + NPpwrd, iadd, .FALSE.)

                        !     Get the pathname
                        cpath = " "
                        CALL holchr(INfo(KIpath), 1, npath, cpath, 1)

                        !     If this data is time-series, and we need to use the compression
                        !     method of the new file, call ZRRTSX, then ZSRTSX via ZCOREC
                        IF ((INfo(NPpwrd + KItype) == 100) .AND. (LTscmp) .AND. &
                              & (INfo(NPpwrd + KIqual) == 0)) THEN

                           IF ((Iftnew(KCompn) > 0) .OR. (INfo(NPpwrd + KIcomp) > 0)) THEN
                              IF (Lretag) THEN
                                 ist = -5
                              ELSE
                                 ist = 0
                              END IF
                              CALL zcorec(Iftold, Iftnew, cpath(1:npath), cpath(1:npath), Ibuff, &
                                    & Kbuff, Iarray, Karray, ist)
                              LProtc = lprot2
                              !     Re-read the record that we just destroyed
                              CALL zgetad(iadd, irec, 1)
                              CALL zgtrec(Iftold, Iarray, NBSIZE, iadd, .FALSE.)
                              CYCLE
                           END IF

                        END IF

                        !     Save pertainent info from the info block
                        nihead = INfo(NPpwrd + KInihe)
                        nchead = INfo(NPpwrd + KInche)
                        nuhead = INfo(NPpwrd + KInuhe)
                        ndata = INfo(NPpwrd + KIndat)
                        iihadd = INfo(NPpwrd + KIaihe)
                        ichadd = INfo(NPpwrd + KIache)
                        iuhadd = INfo(NPpwrd + KIauhe)
                        idadd = INfo(NPpwrd + KIadat)
                        IType = INfo(NPpwrd + KItype)
                        NLdata = INfo(NPpwrd + KIlnda)
                        IF (Lretag) THEN
                           CTag = " "
                        ELSE
                           CALL holchr(INfo(NPpwrd + KItag), 1, NTagc, CTag, 1)
                        END IF

                        nlen = KIqual - KIlnda + 1
                        DO i = 1, nlen
                           j = i + NPpwrd + KIlnda - 1
                           infoco(i) = INfo(j)
                        END DO
                        DO i = 1, NPass
                           j = i + NPpwrd + KIpass - 1
                           IPass(i) = INfo(j)
                        END DO

                        !     Temporary for old dss versions
                        !     Remove June, 1991 *****
                        !     IF (IPASS(1).NE.0) THEN
                        !     CALL ZINQIR (IFTOLD, 'FVER', CV, I)
                        !     I = ICHAR(CV(3:3))
                        !     IF (I.LT.69) THEN
                        !     IPASS(1) = 0
                        !     IPASS(2) = 0
                        !     ENDIF
                        !     ENDIF
                        !*********************************

                        IF ((idadd < 100) .OR. (idadd >= Iftold(KFsize))) THEN
                           IF (MLevel >= 1) WRITE(MUnit, 99008) idadd, cpath(1:npath)
                           99008 FORMAT( &
                                 " -----DSS*** ZCOFIL;  Error: Data Address out of Range", &
                                 &/" Unable to Copy Record.  Data Address:", i12, /, &
                                 &" Pathname: ", a)
                           CYCLE
                        END IF

                        !     Write the data record to the DSS file w/ IFTNEW

                        !     Get multiple user access
                        LWrite = .FALSE.
                        CALL zmultu(Iftnew, .TRUE.)

                        !     Check if new record exists
                        CALL zcheck(Iftnew, cpath(1:npath), npath, jhead, jdata, lfound)

                        !     If the pathname was not found by ZCHECK write new pointers

                        IF (.NOT.lfound) THEN
                           CALL znwrit(Iftnew, cpath(1:npath), npath, nihead, nchead, nuhead, &
                                 & ndata)
                        ELSE
                           IF (lprot2) THEN
                              IF (MLevel >= 2) WRITE(MUnit, 99009) cpath(1:npath)
                              99009 FORMAT(" -----DSS---ZCOFIL:  Write Protection for Existing", &
                                    &" Record (no data written)", /, " Pathname: ", a)
                              CALL zmultu(Iftnew, .FALSE.)
                              CYCLE
                           END IF
                           CALL zowrit(Iftnew, cpath(1:npath), npath, nihead, nchead, nuhead, &
                                 & ndata)
                        END IF

                        !     Update the information block to contain what the old one had
                        !     But don't copy the tag

                        nlen = KItime - KIlnda + 1
                        DO i = 1, nlen
                           j = i + NPpwrd + KIlnda - 1
                           INfo(j) = infoco(i)
                        END DO

                        nlen = KIqual - KIlnda + 1
                        ibeg = KItype - KIlnda + 1
                        DO i = ibeg, nlen
                           j = i + NPpwrd + KIlnda - 1
                           INfo(j) = infoco(i)
                        END DO
                        DO i = 1, NPass
                           j = i + NPpwrd + KIpass - 1
                           INfo(j) = IPass(i)
                        END DO

                        isize = NPpwrd + NInfo
                        CALL zptrec(Iftnew, INfo, isize, IPnbin(JPnbin + NPpwrd + KBainf), .FALSE.)

                        !     Now copy the headers and the data array

                        !     Internal header
                        IF (nihead > 0) THEN
                           n = min0(nihead, Kbuff)
                           ntot = 0
                           iadd = INfo(NPpwrd + KIaihe)
                           Loop_3_1: DO
                              CALL zgtrec(Iftold, Ibuff, n, iihadd, .FALSE.)
                              CALL zptrec(Iftnew, Ibuff, n, iadd, .FALSE.)
                              ntot = ntot + n
                              IF (ntot < nihead) THEN
                                 iihadd = iihadd + n
                                 iadd = iadd + n
                                 n = nihead - ntot
                                 n = min0(n, Kbuff)
                                 CYCLE
                              END IF
                              EXIT Loop_3_1
                           END DO Loop_3_1
                        END IF

                        !     Compression header
                        IF (nchead > 0) THEN
                           n = min0(nchead, Kbuff)
                           ntot = 0
                           iadd = INfo(NPpwrd + KIache)
                           Loop_3_2: DO
                              CALL zgtrec(Iftold, Ibuff, n, ichadd, .FALSE.)
                              CALL zptrec(Iftnew, Ibuff, n, iadd, .FALSE.)
                              ntot = ntot + n
                              IF (ntot < nchead) THEN
                                 ichadd = ichadd + n
                                 iadd = iadd + n
                                 n = nchead - ntot
                                 n = min0(n, Kbuff)
                                 CYCLE
                              END IF
                              EXIT Loop_3_2
                           END DO Loop_3_2
                        END IF

                        !     User Header
                        IF (nuhead > 0) THEN
                           n = min0(nuhead, Kbuff)
                           ntot = 0
                           iadd = INfo(NPpwrd + KIauhe)
                           Loop_3_3: DO
                              CALL zgtrec(Iftold, Ibuff, n, iuhadd, .FALSE.)
                              CALL zptrec(Iftnew, Ibuff, n, iadd, .FALSE.)
                              ntot = ntot + n
                              IF (ntot < nuhead) THEN
                                 iuhadd = iuhadd + n
                                 iadd = iadd + n
                                 n = nuhead - ntot
                                 n = min0(n, Kbuff)
                                 CYCLE
                              END IF
                              EXIT Loop_3_3
                           END DO Loop_3_3
                        END IF

                        !     Data Array
                        IF (ndata > 0) THEN
                           n = min0(ndata, Kbuff)
                           ntot = 0
                           iadd = INfo(NPpwrd + KIadat)
                           Loop_3_4: DO
                              CALL zgtrec(Iftold, Ibuff, n, idadd, .FALSE.)
                              CALL zptrec(Iftnew, Ibuff, n, iadd, .FALSE.)
                              ntot = ntot + n
                              IF (ntot < ndata) THEN
                                 idadd = idadd + n
                                 iadd = iadd + n
                                 n = ndata - ntot
                                 n = min0(n, Kbuff)
                                 CYCLE
                              END IF
                              EXIT Loop_3_4
                           END DO Loop_3_4
                        END IF

                        IF (MLevel >= 3) WRITE(MUnit, 99010) cpath(1:npath)
                        99010 FORMAT(" -----DSS--- ZCOFIL;  Record: ", a)

                        !     Release multiple user access
                        CALL zmultu(Iftnew, .FALSE.)
                        LWrite = .FALSE.

                     END IF
                  END IF
               END IF

            END DO
         END DO

         !     Now, compute new tag-hash code blocks
         CALL zcatfi(Iftnew, lfound, lfound, lfound, .TRUE., lfound)
      END IF
   END IF

   !     IF (LSQSTA) CALL CHRWT (MUNIT, '100' // CHAR(13), 4)
   !     IF (LSQSTA) CALL CHRWT (MUNIT, '100' // CHAR(13) // CHAR(10), 5)

   100 LSqsta = .FALSE.
   LTscmp = .FALSE.
   LProtc = .FALSE.
   LCofil = .FALSE.
   IF (MLevel >= 11) WRITE(MUnit, 99011)
   99011 FORMAT(t6, "-----DSS---Debug:  Exit ZCOFIL")

   RETURN

END SUBROUTINE zcofil
