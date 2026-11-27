!

SUBROUTINE hspsta(Iopt, Nopns, Last, Count, Opn, Omcode, Optno)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Nopns
   INTEGER, INTENT(IN) :: Last
   INTEGER, INTENT(IN) :: Count
   INTEGER, INTENT(IN) :: Opn
   INTEGER, INTENT(IN) :: Omcode
   INTEGER, INTENT(IN) :: Optno
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: bcur, lcur
   REAL(KIND=REAL64), SAVE :: binc, linc
   CHARACTER(1) :: cpct
   INTEGER :: ilen, opt, pct
   CHARACTER(12) :: ltxt
   INTEGER, SAVE :: opct
   CHARACTER(1), DIMENSION(12) :: txt
   EXTERNAL hdmes3, updwin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine to show run status for HSPF

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output
   !     NOPNS  - total number of operations
   !     LAST   - last time interval
   !     COUNT  - number of current time interval
   !     OPN    - number of current operation number
   !     OMCODE - code number of current operation
   !     OPTNO  - number for this operation

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(txt, ltxt)

   !     + + + EXTERNALS + + +

   !     + + +  END SPECIFICATIONS + + +

   IF (Count == 1 .AND. Opn == 1) THEN
      binc = float(1) / float(Last)
      linc = binc * (float(1) / float(Nopns))
      opct = 0
      !WRITE(*,*) 'HSPSTA:HSPSTA:BINC,LINC',BINC,LINC,NOPNS,LAST
      ilen = 12
      opt = 1
      ltxt = "Executing"
      CALL updwin(opt, ilen, txt)
      opt = 2
      ltxt = "  Now    "
      CALL updwin(opt, ilen, txt)
      opt = 4
      ltxt = "Complete "
      CALL updwin(opt, ilen, txt)
   END IF
   bcur = float(Count - 1) * binc
   lcur = float(Opn - 1) * linc
   pct = 100 * (lcur + bcur)
   !WRITE(*,*) 'HSPSTA:HSPSTA:PCT',PCT,COUNT,OPN,IOPT,BCUR,LCUR
   IF (pct/=opct) THEN
      ilen = 1
      cpct = char(pct)
      CALL updwin(Iopt, ilen, cpct)
      IF (pct < 10) THEN
         WRITE(ltxt, 99001) pct

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(i1, "%")
      ELSE IF (pct < 100) THEN
         WRITE(ltxt, 99002) pct
         99002 FORMAT(i2, "%")
      ELSE
         ltxt = "99%"
      END IF
      opt = 3
      CALL hdmes3(opt, ltxt)
   END IF
   opct = pct

END SUBROUTINE hspsta


SUBROUTINE hdmest(Iopt, Messfl, Sclu, Sgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   !
   ! Local variable declarations
   !
   INTEGER :: cont, initfg, olen
   CHARACTER(1), DIMENSION(72) :: txt
   EXTERNAL updwin, wmsgtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write message file text to window

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     SGRP   - screen message group

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + +  END SPECIFICATIONS + + +

   initfg = 1
   olen = 72
   CALL wmsgtt(Messfl, Sclu, Sgrp, initfg, olen, txt, cont)

   CALL updwin(Iopt, olen, txt)

END SUBROUTINE hdmest


SUBROUTINE hdmes2(Iopt, Ktyp, Occur)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Ktyp
   INTEGER, INTENT(IN) :: Occur
   !
   ! Local variable declarations
   !
   INTEGER :: ilen
   CHARACTER(12) :: kname
   EXTERNAL getknm, updwin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write keyword to window

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IOPT    - position to output
   !     KTYP    - type of keyword
   !     OCCUR   - number of occurances

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + +  END SPECIFICATIONS + + +

   CALL getknm(Ktyp, Occur, kname)

   ilen = 12
   CALL updwin(Iopt, ilen, kname)

END SUBROUTINE hdmes2


SUBROUTINE hdmes3(Iopt, Txt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iopt
   CHARACTER(*), INTENT(IN) :: Txt
   !
   ! Local variable declarations
   !
   INTEGER :: ilen
   EXTERNAL updwin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write text to window

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IOPT    - position to output
   !     TXT     - text to write

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + +  END SPECIFICATIONS + + +

   ilen = len(Txt)
   CALL updwin(Iopt, ilen, Txt)

END SUBROUTINE hdmes3


SUBROUTINE hdmesn(Iopt, Inum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Inum
   !
   ! Local variable declarations
   !
   CHARACTER(6) :: cnum
   INTEGER :: ilen
   EXTERNAL updwin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write integer number to window

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output
   !     INUM   - number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   WRITE(cnum, 99001) Inum

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(i6)
   ilen = 6
   CALL updwin(Iopt, ilen, cnum)

END SUBROUTINE hdmesn


FUNCTION ckuser()
   USE scenmod, ONLY: &
         updatestatus
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT8
   IMPLICIT NONE(TYPE, EXTERNAL)
   INTEGER :: ckuser
   !
   ! Local variable declarations
   !
   INTEGER :: iopt, iret
   INTEGER(KIND=INT8), DIMENSION(1) :: jtxt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     ckeck user status - 1 is cancel

   !     INTEGER    UPDATESTATUS
   !!     DLL_IMPORT UPDATESTATUS

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   iopt = 0
   iret = updatestatus(iopt, jtxt)
   IF (iret > 0) THEN
      ckuser = 1
   ELSE
      ckuser = 0
   END IF

END FUNCTION ckuser


SUBROUTINE updwin(Iopt, Ilen, Atxt)
   USE scenmod, ONLY: &
         updatestatus
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT8
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ilen
   INTEGER, INTENT(IN) :: Iopt
   CHARACTER(1), INTENT(IN), DIMENSION(Ilen) :: Atxt
   !
   ! Local variable declarations
   !
   INTEGER :: i, jlen, olen
   INTEGER(KIND=INT8), DIMENSION(256) :: jtxt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write status (nowait) to ms window

   !     INTEGER    UPDATESTATUS
   !!     DLL_IMPORT UPDATESTATUS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IOPT    - position to output
   !     ILEN    - length of text to output
   !     ATXT    - text to output

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !     text to local string
   IF (Iopt == 5) THEN
      olen = 1
      jlen = 1
   ELSE
      IF (Iopt == 1) THEN
         olen = 72
      ELSE IF (Iopt == 2 .OR. Iopt == 4) THEN
         olen = 12
      ELSE IF (Iopt == 3) THEN
         olen = 6
      ELSE IF (Iopt == 10) THEN
         olen = 48
      ELSE IF (Iopt == 6) THEN
         olen = 255
      ELSE
         olen = 6
      END IF
      jlen = Ilen
      IF (jlen > olen) jlen = olen
   END IF
   !WRITE(*,*)'HSPSTA:UPDWIN:stat:',IOPT,OLEN,ILEN,JLEN
   !     text to I*1 array
   jtxt = 32
   i = 1
   DO WHILE (i <= jlen)
      jtxt(i) = ichar(Atxt(i))
      i = i + 1
   END DO
   jtxt(i) = 0
   !IF (IOPT .EQ. 5) WRITE(*,*) 'HSPSTA:slider',JTXT(1),JTXT(2)
   i = updatestatus(Iopt, jtxt)

END SUBROUTINE updwin


SUBROUTINE sdelay(Hunsec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Hunsec
   !
   ! Local variable declarations
   !
   REAL :: otim, tim
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delay specified amount of time

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     HUNSEC - hundredths of a second to delay

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   CALL cpu_time(tim)
   otim = tim + Hunsec
   DO WHILE (otim > tim)
      CALL cpu_time(tim)
   END DO

END SUBROUTINE sdelay


SUBROUTINE hspf_ini(Delt, Opst, Opnd, Opntab, Exupfg, Extwid)
   USE scenmod, ONLY: &
         sync_time
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN), DIMENSION(20, Opnd) :: Opntab
   INTEGER, INTENT(IN) :: Exupfg
   INTEGER, INTENT(IN) :: Extwid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Passes start-up information from HSPF to integrated model driver
   !     program, and returns the number of intervals to run.  If a run
   !     has multiple INSPANs, the driver must be able to respond to
   !     multiple messages from this subroutine, each with its own DELT.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - timestep of run, in minutes
   !     OPST   - first operation of this ingroup
   !     OPND   - last operation of this ingroup
   !     OPNTAB - table of operation information and keys
   !     EXUPFG - flag indicating whether updates are needed from
   !              external driver during the run
   !     EXTWID - maximum inspan width required by external driver

   !     + + + END SPECIFICATIONS + + +

   !     determine whether we need updates
   CALL sync_time(Delt, Opst, Opnd, Opntab, Exupfg, Extwid)

END SUBROUTINE hspf_ini


SUBROUTINE ext_update(Wdmsfl, Fopkey, Lopkey, Osupm)
   USE scenmod, ONLY: &
         m_getstring, &
         updatestatusx
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lopkey
   INTEGER, INTENT(IN), DIMENSION(5) :: Wdmsfl
   INTEGER, INTENT(IN) :: Fopkey
   INTEGER, INTENT(INOUT), DIMENSION(11, Lopkey) :: Osupm
   !
   ! Local variable declarations
   !
   INTEGER :: addr, arcfil, binadd, binu, c, errflg, i, iday, ihr, ilen, imin, imon, imxrc, infil, &
         & iyear, offset, omcode, optno, record, retcod, varsub
   CHARACTER(256) :: arcnam, binnam, dmsg, filnam, msg
   CHARACTER(4) :: ctyp
   CHARACTER(1) :: func
   INTEGER, SAVE :: i0, i1, nvlib
   INTEGER, DIMENSION(512) :: ibuff
   LOGICAL :: mxmsg
   INTEGER, DIMENSION(5), SAVE :: mxsub, varadd
   REAL :: newval, oldval
   CHARACTER(6), DIMENSION(3), SAVE :: oplib
   CHARACTER(6) :: opname, varnam
   CHARACTER(16) :: s
   CHARACTER(80) :: urec
   CHARACTER(6), DIMENSION(5), SAVE :: varlib
   INTEGER, EXTERNAL :: wdgivl
   INTEGER, DIMENSION(5) :: wdmxrc
   CHARACTER(256), DIMENSION(5) :: wdname
   LOGICAL, DIMENSION(5) :: wdopfg
   EXTERNAL flush, gtosvi, gtosvr, mult_update, ptosvr, wdbfin, wdbopn, wdflcl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Pause the run each inspan, read updates from file, and alter OSV as
   !     needed.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - array of WDM file unit numbers, 5th is message file
   !     FOPKEY - pointer to first operation in osuper file
   !     LOPKEY - pointer to last operation in osuper file
   !     OSUPM  - osuper file

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA nvlib, i0, i1/5, 0, 1/
   DATA varlib/"LZS   ", "LZSN  ", "LZETP ", "LZETPM", "INFILT"/
   DATA mxsub/0, 0, 0, 12, 0/
   DATA oplib/"PERLND", "IMPLND", "RCHRES"/
   DATA varadd/864, 514, 881, 626, 515/
   99007 FORMAT(1X, a, 2I5)
   99009 FORMAT(1X, a, 2I5, 1X, a)
   99011 FORMAT(1X, a, i5, 1X, a)
   99012 FORMAT(1X, a, 5I10, 1X, a)

   !     + + + END SPECIFICATIONS + + +

   errflg = 0

   !     close all open WDM files
   DO i = 1, 5
      !        WRITE(99,2020) 'HSPSTA:EXT_UPD:closing',I,WDMSFL(I)
      IF (Wdmsfl(i)/=0) THEN
         INQUIRE(Wdmsfl(i), OPENED=wdopfg(i), NAME=wdname(i))
         IF (wdopfg(i)) THEN
            wdmxrc(i) = wdgivl(Wdmsfl(i), 1, 29)
            IF (i == 5) THEN
               !             special case for message file
               CLOSE(Wdmsfl(i))
               retcod = 0
            ELSE
               CALL wdflcl(Wdmsfl(i), retcod)
            END IF
            !            WRITE(99,2030)  'HSPSTA:EXT_UPD:closed ',
            !     $                   I,WDMSFL(I),WDMXRC(I),RETCOD,TRIM(WDNAME(I))
            WRITE(msg, 99006) "HSPSTA:EXT_UPDATE:closed ", Wdmsfl(i), retcod, trim(wdname(i))
            ilen = len_trim(msg)
            CALL updatestatusx(7, ilen, msg)

            imxrc = wdgivl(Wdmsfl(i), 1, 29)
            IF (wdmxrc(i)/=imxrc .AND. wdmxrc(i) > 0) THEN
               OPEN(UNIT = Wdmsfl(i), FILE=wdname(i), ACCESS="DIRECT", RECL=2048, STATUS="OLD")
               READ(UNIT=Wdmsfl(i), REC=1) ibuff
               !              WRITE(99,*) ' HSPSTA:EXT_UPD:BUFFER STATE:',
               !     $               IBUFF(1),IBUFF(29),IBUFF(31)
               CLOSE(UNIT = Wdmsfl(i))
            END IF

            !            WRITE(99,2040) 'HSPSTA:EXT_UPD:not open',
            !     $                   I,WDMSFL(I),TRIM(WDNAME(I))
         END IF
      END IF
   END DO
   !     be sure io ON 99 is complete
   CALL flush(99)

   !     close binu
   IF (Osupm(1, Fopkey) <= 2) THEN
      !perlnd or implnd
      binadd = 49
   ELSE
      !rchres
      binadd = 48
   END IF
   CALL gtosvi(Osupm(7, Fopkey), binadd, binu)

   INQUIRE(binu, NAME=binnam, ERR=100)
   CLOSE(UNIT = binu)
   GOTO 200
   100 WRITE(99, *) "HSPSTA:EXT_UPDATE:COULD NOT FIND BINU FILE", binu

   !      INQUIRE (99,OPENED=WDOPFG(6),NAME=WDNAME(6))
   !      IF (WDOPFG(6)) THEN
   !        WRITE(*,*) 'ABOUT TO CLOSE 99 ',TRIM(WDNAME(6))
   !        CLOSE(99)
   !      END IF

   !     tell driver that we are ready to begin simulating current period
   200 record = Osupm(7, Fopkey)
   IF (Osupm(1, Fopkey) == 3) THEN
      i = -1
   ELSE
      i = 0
   END IF
   CALL gtosvi(record, i + 84, iyear)
   CALL gtosvi(record, i + 85, imon)
   CALL gtosvi(record, i + 86, iday)
   CALL gtosvi(record, i + 87, ihr)
   CALL gtosvi(record, i + 88, imin)

   WRITE(s, '(i4,"/",i2,"/",i2,"/",i2,"/",i2)') iyear, imon, iday, ihr, imin
   WRITE(*, *) "(HSPF NEEDUPDATE AT " // s // ")"
   WRITE(99, 99010) "HSPSTA:EXT_UPDATE:", "(HSPF NEEDUPDATE AT " // s // ")"

   !     pause until receive filename from driver
   !Write (99,*) 'Wait for Msg from Driver'
   CALL m_getstring(dmsg)
   !     READ (*,*) DMSG

   !      Write(99,2050) 'HSPSTA:EXT_UPDATE:Msg from Driver:', trim(dmsg)

   READ(dmsg, 99001, ERR=300) filnam

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(7X, a80)
   GOTO 400
   300 WRITE(99, 99010) "HSPSTA:EXT_UPDATE:" // "Error reading filename from:", trim(msg)
   errflg = 1

   400 WRITE(msg, 99010) "HSPSTA:EXT_UPDATE:readfile:", trim(filnam)
   ilen = len_trim(msg)
   CALL updatestatusx(7, ilen, msg)
   !      Write(99,2050) 'HSPSTA:EXT_UPDATE:readfile:',trim(filnam)

   IF (errflg == 0) THEN
      !       process change file
      infil = 115
      OPEN(infil, FILE=filnam, STATUS="OLD", ERR=450, IOSTAT=i)
      GOTO 500
      450 WRITE(*, *) "(EXT_UPDATE:FileOpenErrorUpd:", i - 16384, ")"
      errflg = 1

      !        Write(99,2060) 'HSPSTA:EXT_UPDATE:file opened',
      !     $                  INFIL,TRIM(FILNAM)
      !Write(*,*) '(EXT_UPDATE:File Opened)'

      500 arcfil = 116
      arcnam = trim(filnam) // "s"
      !        Write(99,*) '  readfile',trim(arcnam)

      OPEN(arcfil, FILE=arcnam, POSITION="APPEND", ERR=550, IOSTAT=i)

      GOTO 600
      550 WRITE(*, 99010) "(HSPSTA:EXT_UPDATE:FileOpenErrorArc:", i - 16384, ")"
      errflg = 1

      !Write(99,*) '  file opened',ARCFIL,TRIM(ARCNAM)
      !Write(*,*) '(EXT_UPDATE:File Opened)'

   END IF

   600 IF (errflg == 0) THEN
      DO
         !       loop through all lines in file
         READ(infil, 99002, ERR=700, END=700) urec
         99002 FORMAT(a80)
         !WRITE(99,*) '  read UREC:' // UREC
         WRITE(msg, 99006) "HSPSTA:EXT_UPDATE:urec:" // trim(urec)
         ilen = len_trim(msg)
         CALL updatestatusx(7, ilen, msg)

         READ(urec, 99003, ERR=700, END=700) ctyp
         99003 FORMAT(a4)
         !WRITE(99,*) '  read CTYP:' // CTYP

         IF (ctyp == "MULT") THEN
            !           change multiplication factor desired
            !WRITE(99,*) '  found MULT'
            CALL mult_update(arcfil, urec, Fopkey, Lopkey, Osupm, iyear, imon, iday, ihr, imin)
         ELSE
            !           change parameter value desired
            READ(urec, 99004, ERR=700, END=700) opname, optno, varnam, varsub, newval, func
            99004 FORMAT(a6, i5, 1X, a6, i5, 1X, f10.0, 1X, a1)
            DO i = 1, 3
               IF (opname == oplib(i)) omcode = i
            END DO
            !            write(99,*) '  read record from file',OPNAME,OMCODE,OPTNO,
            !     $                     VARNAM,VARSUB,NEWVAL,FUNC

            !           find operation that this applies to
            record = 0
            DO i = Fopkey, Lopkey
               IF ((Osupm(1, i) == omcode) .AND. (Osupm(2, i) == optno)) record = Osupm(7, i)
            END DO

            IF (record > 0) THEN
               !             found operation - now determine variable address
               DO i = 1, nvlib
                  IF (varnam == varlib(i)) THEN
                     !                 found variable name - update

                     !                 compute address in terms of record and offset
                     IF ((varsub >= 1) .AND. (varsub <= mxsub(i))) THEN
                        addr = varadd(i) + varsub - 1
                     ELSE
                        addr = varadd(i)
                     END IF
                     offset = mod(addr, 500)
                     record = record + (addr - offset) / 500
                     !                 keep old value - add archiving function in final
                     CALL gtosvr(record, offset, oldval)

                     !                  IF (FUNC .NE. ' ') THEN
                     !                    WRITE(99,*) '  adjust value:',FUNC,OLDVAL,NEWVAL
                     !                  END IF

                     IF (func == "+") THEN
                        newval = oldval + newval
                     ELSE IF (func == "-") THEN
                        newval = oldval - newval
                     ELSE IF (func == "*") THEN
                        newval = oldval * newval
                     END IF

                     !                 finally update variable value
                     CALL ptosvr(record, offset, newval)
                     !                  WRITE (99,*) 'Reset ',VARNAM,OLDVAL,NEWVAL
                     WRITE(arcfil, 99005) iyear, imon, iday, ihr, imin, opname, optno, varnam, &
                           & varsub, oldval, newval

                     !     + + + OUTPUT FORMATS + + +
                     99005 FORMAT(i5, 4I3, 1X, a6, i4, 1X, a6, i5, 2E12.4)
                  END IF
               END DO
            END IF

            !       end of loop to process line
         END IF
      END DO

      !       finished processing file
   END IF
   700 CLOSE(arcfil)
   CLOSE(infil, STATUS="DELETE")

   !       reopen binu
   !     1        FORM='UNFORMATTED',POSITION='APPEND',ACTION='DENYNONE')
   IF (binu > 0) OPEN(UNIT = binu, FILE=binnam, ACCESS="SEQUENTIAL", FORM="UNFORMATTED", &
         &POSITION="APPEND", ACTION="READWRITE")

   !     reopen all previusly opened WDM files
   CALL wdbfin
   DO i = 5, 1, -1
      IF (wdopfg(i)) THEN
         c = 0
         mxmsg = .FALSE.
         Loop_2_1: DO
            c = c + 1
            IF (i == 5) THEN
               CALL wdbopn(Wdmsfl(i), wdname(i), i1, retcod)
            ELSE
               CALL wdbopn(Wdmsfl(i), wdname(i), i0, retcod)
            END IF
            IF (retcod == 0) THEN
               imxrc = wdgivl(Wdmsfl(i), 1, 29)
               IF (wdmxrc(i) > imxrc) THEN
                  !               file buffer problem - compiler or op sys
                  IF (mxmsg .EQV. .FALSE.) THEN
                     mxmsg = .TRUE.
                     WRITE(99, 99008) "HSPSTA:EXT_UPD:MXREC PROBLEM ", i, Wdmsfl(i), wdmxrc(i), &
                           & imxrc, trim(wdname(i))
                     99008 FORMAT(1X, a, 4I5, 1X, a)
                     CALL wdflcl(Wdmsfl(i), retcod)
                     OPEN(UNIT = Wdmsfl(i), FILE=wdname(i), ACCESS="DIRECT", RECL=2048, &
                           &STATUS="OLD")
                     READ(UNIT=Wdmsfl(i), REC=1) ibuff
                     WRITE(99, *) " HSPSTA:EXT_UPD:BUFFER STATE:", ibuff(1), ibuff(29), ibuff(31)
                     CLOSE(UNIT = Wdmsfl(i))
                     retcod = -1
                  ELSE
                     !                 hopeless
                     c = 100000
                     retcod = -1
                  END IF
               END IF
            END IF
            IF (retcod == 0 .OR. c >= 100000) THEN
               wdmxrc(i) = imxrc

               !          WRITE(99,2070) ' HSPSTA:EXT_UPDATE:opnWdmFile',
               !     1                I,WDMSFL(I),RETCOD,C,IMXRC,TRIM(WDNAME(I))
               IF (retcod/=0) THEN
                  WRITE(99, *) "  HSPSTA:EXT_UPDATE:error opening WDM"
                  !           be sure io ON 99 is complete
                  CALL flush(99)
                  !C           force buffer clear
                  !            CLOSE(99)
                  !            OPEN(99,"ERROR.FIL",ACCESS="APPEND")
               END IF

               WRITE(msg, 99006) "HSPSTA:EXT_UPDATE:openwdm ", Wdmsfl(i), retcod, trim(wdname(i))
               ilen = len_trim(msg)
               CALL updatestatusx(7, ilen, msg)
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
   END DO
   99006 FORMAT(1X, a, 2I3, 1X, a)
   99010 FORMAT(1X, a, 1X, a)

END SUBROUTINE ext_update


SUBROUTINE mult_update(Arcfil, Urec, Fopkey, Lopkey, Osupm, Iyear, Imon, Iday, Ihr, Imin)
   USE scenmod, ONLY: &
         updatestatusx
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lopkey
   INTEGER, INTENT(IN) :: Arcfil
   CHARACTER(80), INTENT(IN) :: Urec
   INTEGER, INTENT(IN) :: Fopkey
   INTEGER, INTENT(INOUT), DIMENSION(11, Lopkey) :: Osupm
   INTEGER, INTENT(IN) :: Iyear
   INTEGER, INTENT(IN) :: Imon
   INTEGER, INTENT(IN) :: Iday
   INTEGER, INTENT(IN) :: Ihr
   INTEGER, INTENT(IN) :: Imin
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(6) :: datim
   CHARACTER(1) :: func
   INTEGER :: i0, ilen, snum, tnum
   CHARACTER(256) :: msg
   REAL :: mult
   CHARACTER(6) :: sgrpn, smemn, svol, tgrpn, tmemn, tvol
   INTEGER, DIMENSION(2) :: smemsb, tmemsb
   EXTERNAL updmft
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Read multiplication factor update, alter time series
   !     instructions as needed.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ARCFIL - unit number of archive file
   !     UREC   - mult factor change record
   !     FOPKEY - pointer to first operation in osuper file
   !     LOPKEY - pointer to last operation in osuper file
   !     OSUPM  - osuper file
   !     IYEAR  - year of mfactr update
   !     IMON   - month of mfactr update
   !     IDAY   - day of mfactr update
   !     IHR    - hour of mfactr update
   !     IMIN   - minute of mfactr update

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   READ(Urec, 99001, ERR=100, END=100) svol, snum, sgrpn, smemn, smemsb, mult, func, tvol, tnum, &
         & tgrpn, tmemn, tmemsb

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(5X, a6, i4, 2A6, 2I2, f10.0, a1, 1X, a6, i4, 2A6, 2I2)

   !      WRITE(99,2000)  ' HSPSTA:MULT_UPDATE:urec:', TRIM(UREC)
   WRITE(msg, 99002) " HSPSTA:MULT_UPDATE:urec:", trim(Urec)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(1X, a, 1X, a)
   ilen = len_trim(msg)
   CALL updatestatusx(7, ilen, msg)

   datim(1) = Iyear
   datim(2) = Imon
   datim(3) = Iday
   datim(4) = Ihr
   datim(5) = Imin
   datim(6) = 0

   !     use updmft from specact to update the mfact in the tsins
   CALL updmft(i0, Arcfil, Fopkey, Lopkey, Osupm, svol, snum, sgrpn, smemn, smemsb, tvol, tnum, &
         & tgrpn, tmemn, tmemsb, mult, func, datim, i0)

   RETURN
   100 WRITE(99, *) "*** HSPSTA:MULT_UPDATE:error reading urec ***"
   WRITE(99, *) trim(Urec)
   WRITE(99, *) "xxxxxSSSSSSNNNNGGGGGGMMMMMM1122FFFFFFFFFF" // "OXTTTTTTNNNNGGGGGGMMMMMM1122"

END SUBROUTINE mult_update
