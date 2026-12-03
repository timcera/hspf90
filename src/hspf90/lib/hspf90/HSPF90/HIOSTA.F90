SUBROUTINE gstvfl(Messu, Msgfl, Stfil, Sdatim)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_crintp_storage, ONLY: &
         ecount => crinspec_ecount, &
         nopns => crinspec_nopns, &
         opntab => crinspec_opntab
   USE hspf_crintp_parameters, ONLY: maxopn
   USE hspf_vname_state, ONLY: optyl1
   USE hspf_status_state, ONLY: &
         maxsta, &
         maxstc, &
         maxosv, &
         colcnt, &
         repcod, &
         repstp, &
         repdat, &
         rstdat, &
         coldat, &
         stacnt, &
         opnum, &
         typ, &
         addr, &
         osvrst, &
         osvren, &
         osv, &
         crcod, &
         opnam, &
         varnam, &
         sub, &
         stnam, &
         osvr, &
         osvd
   USE hspf_special_quantity_state, ONLY: nvqd, &
         uvqadd
   USE hspf_special_user_variable_state, ONLY: spucnt, &
         spupos, &
         spuadd, &
         spuvn1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read file containing status of state variables.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Stfil
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number of message file
   !     STFIL  - unit number of status file
   !     SDATIM - starting date/time
   !     NDELT  - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1, i6, i60
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bgrp, dadd, endfg, errflg, hdrfg, i, ival, j, laddr, len, line, loind, lopnum, &
         loptyp, ltype, sclu, sgrp, uadd, ukwd, upos, uvq
   CHARACTER(15) :: caddr
   CHARACTER(1), DIMENSION(15) :: caddr1
   CHARACTER(1), DIMENSION(1000) :: cbuf1
   CHARACTER(1000) :: cbuff
   CHARACTER(12), DIMENSION(MAXSTC) :: cval
   CHARACTER(1), DIMENSION(12, MAXSTC) :: cval1
   REAL(KIND=REAL64) :: dval
   CHARACTER(1), DIMENSION(6) :: lopna1
   CHARACTER(6) :: lopnam, opvar
   INTEGER, DIMENSION(3) :: nsub
   REAL :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(lopnam, lopna1), (caddr, caddr1), (cbuff, cbuf1), (cval, cval1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, daddr, opnno, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i6, i60/0, 1, 6, 60/
   DATA r0/0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL cktcod, getosv, mkaddr, omsg, omstc, omsti, putosv, spnxdt, spvqup, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !      WRITE(99,*) 'HIOSTA:GSTVFL:NOPNS:',NOPNS

   sclu = 220

   line = 0
   hdrfg = 0
   endfg = 0

   !     initialize common block
   COlcnt = 0
   STacnt = 0
   REpcod = 0
   REpstp = 0
   DO i = 1, 5
      REpdat(i) = Sdatim(i)
      RStdat(i) = Sdatim(i)
   END DO

   !       read records until end of file
   100 errflg = 0
   laddr = 0
   READ(Stfil, 99001, END=200, ERR=200) cbuff

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a1000)
   GOTO 300
   200 endfg = 1
   300 IF (endfg == 0) THEN
      !         line read successfully
      line = line + 1
      IF (line == 1) THEN
         !           first line of file
         IF (cbuff(1:2)/="  ") THEN
            !             first line can specify periodic status saves
            hdrfg = 1
            READ(cbuff, 99002, ERR=310) STnam, COlcnt, CRcod, REpstp
            99002 FORMAT(a15, i5, 3X, a2, i5)
            GOTO 320
            !               error reading header line
            310 i = 30
            CALL omstc(i, cbuf1(1))
            sgrp = 11
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
            errflg = 1

            !               check repeat code
            320 IF (errflg == 0) CALL cktcod(CRcod, Messu, Msgfl, sclu, ECount, errflg, REpcod)

            IF (errflg == 0) THEN
               !               get column header dates
               READ(cbuff, 99003, ERR=325)((COldat(i, j), i = 1, 5), j = 1, COlcnt)
               99003 FORMAT(30X, 75(i4, 4I2))
               GOTO 330
               !                 error reading column header dates
               325 sgrp = 12
               CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
               errflg = 1
            END IF

            330 IF (errflg == 0) THEN
               !               check for periodic dates
               !                 periodic status saves requested
               IF (REpcod >= 3) CALL spnxdt(REpcod, REpstp, i1, REpdat)
            END IF
         END IF
      END IF

      IF (hdrfg == 0) THEN
         !           this should be a normal status line

         IF (STacnt < MAXSTA) THEN
            !             process this line of status file
            READ(cbuff, 99004, ERR=340) lopnam, lopnum, caddr, ltype, (cval(i), i = 1, COlcnt)
            99004 FORMAT(2X, a6, i3, 1X, a15, i3, 75A12)
            GOTO 350
            !               error reading status line
            340 i = 30
            CALL omstc(i, cbuf1(1))
            sgrp = 13
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
            errflg = 1

            350 IF (errflg == 0) THEN
               !               valid line

               !               first check operation type
               IF (lopnam == "GLOBAL") THEN
                  !                 workspace variable

                  opvar = caddr(1:6)
                  IF (SPucnt >= 1) THEN
                     !                   check for workspace variable name
                     ukwd = chkstr(i6, SPucnt, caddr1, SPuvn1)
                     IF (ukwd >= 1) THEN
                        !                     variable name exists
                        upos = SPupos(ukwd)
                        IF (SPuadd(upos) < 0) THEN
                           !                       found workspace variable

                           !                       find target uvquan with this address
                           uvq = 0
                           Loop_1_1: DO
                              uvq = uvq + 1
                              IF (uvq <= NVqd) THEN
                                 !                           check this
                                 !                             put index into address with negative
                                 ! value
                                 IF (SPuadd(upos) == UVqadd(uvq)) laddr = -uvq
                              END IF
                              IF ((laddr/=0) .OR. (uvq >= NVqd)) THEN

                                 IF (laddr == 0) THEN
                                    !                         error - no uvquan found at target
                                    ! address
                                    i = 6
                                    CALL omstc(i, caddr1(1))
                                    i = -laddr
                                    CALL omsti(i)
                                    sgrp = 14
                                    CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                                    errflg = 1
                                 END IF
                                 EXIT Loop_1_1
                              END IF
                           END DO Loop_1_1
                        ELSE
                           !                       variable name not a workspace variable
                           errflg = 1
                           i = 6
                           CALL omstc(i, caddr1(1))
                           sgrp = 15
                           CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                        END IF
                     ELSE
                        !                     workspace variable name not recognized
                        errflg = 1
                        i = 6
                        CALL omstc(i, caddr1(1))
                        sgrp = 16
                        CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                     END IF
                  ELSE
                     !                   no workspace variables defined
                     errflg = 1
                     i = 6
                     CALL omstc(i, caddr1(1))
                     sgrp = 17
                     CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                  END IF
               ELSE
                  !                 should be osv variable
                  loptyp = chkstr(i6, i60, lopna1, OPtyl1)
                  IF (loptyp <= 0) THEN
                     !                   invalid operation type
                     errflg = 1
                     i = 6
                     CALL omstc(i, lopna1)
                     sgrp = 18
                     CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                  END IF

                  IF (errflg == 0) THEN
                     !                   operation type valid - check for active operation
                     loind = opnno(lopnam, lopnum, lopnum, MAXOPN, OPntab, i1, NOpns)
                     !                     operation not active - skip this variable
                     IF (loind <= 0) errflg = 1
                  END IF

                  IF (errflg == 0) THEN
                     !                   active operation - check variable name
                     bgrp = 9
                     CALL mkaddr(i1, caddr, Messu, Msgfl, sclu, bgrp, loptyp, errflg, opvar, nsub, &
                           laddr)
                  END IF
               END IF

               IF (errflg == 0) THEN
                  !                 check variable type
                  !                   variable type defaults to real
                  IF (ltype == 0) ltype = 3
                  IF ((ltype <= 1) .OR. (ltype >= 5)) THEN
                     !                   error - invalid type code
                     errflg = 1
                     i = 6
                     CALL omstc(i, caddr1(1))
                     CALL omsti(ltype)
                     sgrp = 19
                     CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                  END IF
               END IF

               IF (errflg == 0) THEN
                  !                 valid variable - process
                  STacnt = STacnt + 1
                  len = zlntxt(cval(COlcnt))
                  IF (len >= 1) THEN
                     !                   non-blank value used first time to set variable
                     IF (ltype == 2) THEN
                        !                     read integer value
                        READ(cval(COlcnt), 99005, ERR=352) ival
                        99005 FORMAT(i12)
                        GOTO 356
                        !                       error reading integer value
                        352 i = 6
                        CALL omstc(i, caddr1(1))
                        i = 12
                        CALL omstc(i, cval1(1, COlcnt))
                        sgrp = 20
                        CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                        errflg = 1
                     ELSE
                        !                     read real value
                        READ(cval(COlcnt), 99006, ERR=354) rval
                        99006 FORMAT(f12.0)
                        GOTO 356
                        !                       error reading real value
                        354 i = 6
                        CALL omstc(i, caddr1(1))
                        i = 12
                        CALL omstc(i, cval1(1, COlcnt))
                        sgrp = 21
                        CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
                        errflg = 1
                     END IF

                     356 IF (laddr >= 1) THEN
                        !                     update current value in osv
                        CALL getosv(OPntab(7, loind), OPntab(8, loind), MAXOSV, OSv)
                        IF (ltype == 2) THEN
                           !                       update integer value
                           OSv(laddr) = ival
                        ELSE IF (ltype == 3) THEN
                           !                       update real value
                           OSvr(laddr) = rval
                        ELSE IF (ltype == 4) THEN
                           !                       update double precision value
                           dadd = daddr(laddr)
                           OSvd(dadd) = rval
                        END IF
                        CALL putosv(OPntab(7, loind), OPntab(8, loind), MAXOSV, OSv)
                        dval = rval
                        CALL spvqup(i1, loind, laddr, i0, i0, ival, r0, rval, r0, dval, i1)
                     ELSE IF (laddr <= -1) THEN
                        !                     update uvquans based on this address
                        dval = rval
                        uadd = UVqadd(-laddr)
                        CALL spvqup(i1, i0, uadd, i0, i0, ival, r0, rval, r0, dval, i1)
                     END IF
                  END IF

                  IF (errflg == 0) THEN
                     !                   save info for write
                     OPnam(STacnt) = lopnam
                     OPnum(STacnt) = lopnum
                     VArnam(STacnt) = opvar
                     TYp(STacnt) = ltype
                     ADdr(STacnt) = laddr
                     SUb(1, STacnt) = caddr(7:9)
                     SUb(2, STacnt) = caddr(10:12)
                     SUb(3, STacnt) = caddr(13:15)
                     IF (laddr >= 1) THEN
                        !                     osv variable - save keys
                        OSvrst(STacnt) = OPntab(7, loind)
                        OSvren(STacnt) = OPntab(8, loind)
                     ELSE
                        !                     workspace variable - dummy keys
                        OSvrst(STacnt) = 0
                        OSvren(STacnt) = 0
                     END IF
                  END IF
               END IF
            END IF
         ELSE
            !             warning - too many variables
            sgrp = 22
            CALL omsti(MAXSTA)
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
            endfg = 1
         END IF
      END IF
   END IF
   hdrfg = 0
   IF (endfg == 0) GOTO 100

   !     reinitialize column counter for write
   COlcnt = 0

END SUBROUTINE gstvfl


SUBROUTINE pstvfl(Stfil, Curivl, Delt, Nopns, Lstcal, Messu, Msgfl, Ecount)
   USE hspf_status_state, ONLY: &
         maxstc, &
         maxosv, &
         colcnt, &
         repcod, &
         repstp, &
         repdat, &
         rstdat, &
         coldat, &
         stacnt, &
         opnum, &
         typ, &
         addr, &
         osvrst, &
         osvren, &
         osv, &
         stval, &
         stvalr, &
         crcod, &
         opnam, &
         varnam, &
         sub, &
         stnam, &
         osvr, &
         osvd
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write file containing status of state variables.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stfil
   INTEGER, INTENT(IN) :: Curivl
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Nopns
   INTEGER, INTENT(IN) :: Lstcal
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STFIL  - unit number of status file
   !     CURIVL - current interval of run
   !     DELT   - interval of run in minutes
   !     NOPNS  - total number of operations in run
   !     LSTCAL - flag indicating last interval of run
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     ECOUNT - count of status file errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: decpla, i1, i2, i5, len, sigdig

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: curdat
   INTEGER :: dadd, doitfg, donefg, en, i, ival, j, osvsav, sclu, sgrp, st, typfg
   CHARACTER(1), DIMENSION(1000) :: obuf1
   CHARACTER(1000) :: obuff
   REAL :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daddr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, i2, i5/1, 2, 5/
   DATA len, sigdig, decpla/12, 6, 5/

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, decchx, exdate, getosv, gtquan, omsg, omstc, omsti, spckdt, spnxdt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 220

   doitfg = -1

   IF ((Lstcal == 1) .OR. (REpcod >= 3)) THEN
      !       compute current date
      CALL copyi(i5, RStdat, curdat)
      i = Curivl * Delt
      CALL spnxdt(i2, i, i1, curdat)
   END IF
   IF (Lstcal == 1) THEN
      !       last interval of run - always write
      doitfg = 1
   ELSE IF (REpcod >= 3) THEN
      !       compare against repeat date
      CALL spckdt(curdat, REpdat, doitfg)
      IF (doitfg >= 0) THEN
         !         update repeat date until beyond current date
         donefg = -1
         Loop_1_1: DO
            CALL spnxdt(REpcod, REpstp, i1, REpdat)
            CALL spckdt(REpdat, curdat, donefg)
            IF (donefg > 0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

   IF (doitfg >= 0) THEN
      !       status file must be written
      COlcnt = COlcnt + 1
      IF (COlcnt <= MAXSTC) THEN
         !         there is room to add a column

         !         initialize file and data
         REWIND(Stfil)

         !         write header
         CALL exdate(curdat, COldat(1, COlcnt))
         COldat(1, COlcnt) = mod(COldat(1, COlcnt), 100)
         WRITE(Stfil, 99004) STnam, COlcnt, CRcod, REpstp, ((COldat(i, j), i = 1, 5), j = 1, COlcnt)
         99004 FORMAT(a15, i5, 3X, a2, i5, 75(2X, 5I2.2))

         !         begin loop on status file lines
         osvsav = -1
         DO i = 1, STacnt

            !           initialize output buffer for current line

            !            WRITE(99,*) 'HIOSTA:PSTVFL',I,OSVRST(I),OSVREN(I),ADDR(I)
            WRITE(obuff, 99001) OPnam(i), OPnum(i), VArnam(i), (SUb(j, i), j = 1, 3), TYp(i)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(2X, a6, i3, 1X, a6, 3A3, i3)
            IF (obuff(9:11) == "  0") obuff(9:11) = "   "
            IF (obuff(19:21) == "  0") obuff(19:21) = "   "
            IF (obuff(22:24) == "  0") obuff(22:24) = "   "
            IF (obuff(25:27) == "  0") obuff(25:27) = "   "

            !           now fetch current value of variable

            IF (ADdr(i) >= 1) THEN
               !             this is an osv variable

               !               need different osv than last osv variable
               IF (OSvrst(i)/=osvsav) CALL getosv(OSvrst(i), OSvren(i), MAXOSV, OSv)
               IF (TYp(i) == 2) THEN
                  !               write integer value
                  STval(i, COlcnt) = OSv(ADdr(i))
               ELSE IF (TYp(i) == 3) THEN
                  !               write real value
                  STvalr(i, COlcnt) = OSvr(ADdr(i))
               ELSE IF (TYp(i) == 4) THEN
                  !               write double precision value
                  dadd = daddr(ADdr(i))
                  STvalr(i, COlcnt) = REAL(OSvd(dadd), KIND=KIND(STvalr(i, COlcnt)))
               END IF
            ELSE
               !             workspace variable
               j = Nopns + 1
               CALL gtquan(ADdr(i), Curivl, j, ival, rval, typfg)
               IF (typfg/=TYp(i)) THEN
                  !               error bug - types should match
                  sgrp = 31
                  j = 6
                  CALL omstc(j, VArnam(i))
                  CALL omsti(TYp(i))
                  CALL omsti(typfg)
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE IF (typfg == 2) THEN
                  !               integer
                  STval(i, COlcnt) = ival
               ELSE IF (typfg >= 3) THEN
                  !               real
                  STvalr(i, COlcnt) = rval
               END IF
            END IF

            !           finally write out buffer
            DO j = 1, COlcnt
               en = 30 + j * len
               st = en - len + 1
               IF (TYp(i) == 2) THEN
                  !               integer values
                  WRITE(obuff(st:en), 99003) STval(i, j)
                  99003 FORMAT(i12)
                  !                WRITE(99,*) 'HIOSTA:PSTVFL,stval:',STVAL(I,J)
               ELSE
                  !               real values
                  CALL decchx(STvalr(i, j), len, sigdig, decpla, obuf1(st))
                  !                WRITE(99,*) 'HIOSTA:PSTVFL,stvalr:',STVALR(I,J)
               END IF
            END DO
            WRITE(Stfil, 99002)(obuf1(j), j = 1, en)
            99002 FORMAT(1000A1)

         END DO
      END IF
   END IF

END SUBROUTINE pstvfl
