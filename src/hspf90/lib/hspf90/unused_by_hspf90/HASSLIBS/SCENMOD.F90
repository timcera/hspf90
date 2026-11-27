MODULE scenmod
   USE iso_c_binding
   IMPLICIT NONE(TYPE, EXTERNAL)

   PUBLIC m_simscn, m_actscn, m_copscn, m_repuci
   PUBLIC m_delscn, m_ucisav, m_globlk, m_deluci
   PUBLIC m_gtnxkw, m_xtable, m_xblock, m_putuci, m_xtinfo
   PUBLIC m_wmsgtw, m_wmsgth, m_xblockex, m_xtableex
   PUBLIC m_setdbg, m_spiph, updatestatus, updatestatusx
   PUBLIC m_hgeti, m_hgetc, m_hputc, m_gtins, m_pbmpar
   PUBLIC m_delbmp, m_msgunit, m_newdsn, m_newfil
   PUBLIC m_filsta, m_set_driver, sync_time
   PUBLIC m_getstring
   PRIVATE

   TYPE filtyp
      CHARACTER(LEN=64) :: nam
      INTEGER :: fun
   END TYPE filtyp

   TYPE(filtyp), SAVE :: msg, uci, wdm(4), ech
   INTEGER, SAVE :: files(15)
   INTEGER, SAVE :: i0 = 0
   INTEGER, SAVE :: i1 = 1
   INTEGER, SAVE :: unit_flg
   INTEGER, SAVE :: ecount
   INTEGER, SAVE :: dbglev = 0
   INTEGER(KIND=c_intptr_t), SAVE :: hpin = 0
   INTEGER(KIND=c_intptr_t), SAVE :: hpout = 0
   INTEGER, SAVE :: mod_integ_flag = 0
   REAL, SAVE :: mod_integ_timestep = 0 !days
   CHARACTER(LEN=256), SAVE :: mod_integ_filename = ""
   LOGICAL, SAVE :: dbgpau = .FALSE.

CONTAINS

   SUBROUTINE m_spiph(Hin, Hout)
      USE win32
      USE iso_c_binding
      INTEGER(KIND=C_intptr_t), INTENT(IN) :: Hin, Hout
      CHARACTER(LEN=20) :: s

      HPin = Hin
      HPout = Hout
      WRITE(s, 99001) Hin, Hout
      99001 FORMAT("In M_SPIPH", 2I5)
      CALL updatestatusx(7, 20, s)

   END SUBROUTINE m_spiph


   SUBROUTINE updatestatusx(Iopt, Ilen, Atxt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Iopt
      INTEGER, INTENT(IN) :: Ilen
      CHARACTER(*), INTENT(IN) :: Atxt
      !
      ! Local variable declarations
      !
      INTEGER :: i, j
      INTEGER(KIND=INT8), DIMENSION(256) :: jtxt
      !
      ! End of declarations
      !

      !text to I*1 array
      jtxt = 32
      i = 1
      DO WHILE (i <= Ilen .AND. i < 256)
         jtxt(i) = ichar(Atxt(i:i))
         i = i + 1
      END DO
      jtxt(i) = 0
      j = updatestatus(Iopt, jtxt)

   END SUBROUTINE updatestatusx


   INTEGER FUNCTION updatestatus(I, J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8, &
            INT16
      USE win32
      USE iso_c_binding

      INTEGER, INTENT(IN) :: I
      INTEGER(KIND=INT8) :: J(*)

      INTEGER :: l

      CHARACTER(LEN=255) :: t, o, x
      INTEGER(KIND=INT16) :: s(257)
      INTEGER(KIND=INT8) :: m(200)

      INTEGER(KIND=C_long) :: nstdhandle
      INTEGER(KIND=C_intptr_t) :: hconsoleoutput
      INTEGER(KIND=C_long) :: status
      CHARACTER(514) :: smap
      CHARACTER(200) :: mmap
      INTEGER(KIND=C_long) :: p
      INTEGER(KIND=C_long) :: k
      TYPE(overlapped_t), POINTER :: lpoverlapped
      CHARACTER(1) :: cnull
      INTEGER(KIND=c_int32_t) :: notused

      INTEGER(KIND=C_long) :: lr, la, lm

      EQUIVALENCE(s, smap)
      EQUIVALENCE(m, mmap)

      cnull = c_null_char

      updatestatus = 0 !assume ok

      !WRITE(*,*) "UPDATESTATUS:" , HPOUT, HPIN, MSG%FUN

      IF (I > 0) THEN
         IF (HPout > 0) THEN
            p = 0
            t = ""
            Loop_1_1: DO
               p = p + 1
               IF (J(p) == 0) THEN !got it all
                  p = len_trim(t)
                  IF (I == 5) THEN
                     WRITE(x, "(I2.1)") J(1)
                     p = len_trim(x)
                     o = "(PROGRESS " // x(1:p) // ")"
                     !WRITE(*,*) "Percent:",X(1:P)," ",O
                  ELSE
                     IF (I < 10) THEN
                        WRITE(x, '("(MSG",I1)') I
                     ELSE IF (I == 10) THEN
                        x = "(MSG10"
                     ELSE IF (I == 99) THEN
                        x = "(MSG99"
                     END IF
                     o = x(1:len_trim(x)) // " " // t(1:p) // ")"
                  END IF
                  p = len_trim(o)
                  IF (DBglev > 0) THEN
                     WRITE(*, *) p, ":", o(1:p)
                     IF (DBgpau) READ(*, *)
                  END IF
                  IF (I/=0) THEN
                     DO k = 1, p
                        s(k) = ichar(o(k:k))
                     END DO
                     p = p + 1
                     s(p) = 0
                     p = p * 2
                     l = writefile(HPout, smap, p, k, lpoverlapped)
                     IF (DBglev > 0) THEN
                        WRITE(*, *) "Write:", HPout, p, l, k
                        IF (DBgpau) READ(*, *)
                     END IF
                  END IF
                  EXIT Loop_1_1
               ELSE
                  t(p:p) = achar(J(p))
               END IF
            END DO Loop_1_1
         END IF
      ELSE IF (HPin > 0) THEN
         ! check for user messages
         l = peeknamedpipe(HPin, cnull, notused, lr, la, lm)
         IF (l/=0 .AND. la > 0) THEN ! a message
            l = readfile(HPin, mmap, la, lr, lpoverlapped)
            IF (DBglev > 0) THEN
               WRITE(*, *) "A message!", HPin, l, la, lr, m(1)
               IF (DBgpau) READ(*, *)
            END IF
            IF (m(1) == ichar("P")) THEN ! pause
               la = 0
               DO WHILE (la == 0)
                  l = peeknamedpipe(HPin, cnull, notused, lr, la, lm)
               END DO
            END IF
            IF (m(1) == ichar("C")) updatestatus = 1
            ! cancel
         END IF
      END IF

   END FUNCTION updatestatus


   SUBROUTINE m_setdbg(Lev)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Lev
      !
      ! End of declarations
      !

      IF (Lev < 0) THEN
         DBgpau = .TRUE.
      ELSE
         DBgpau = .FALSE.
      END IF
      DBglev = abs(Lev)
      !WRITE(*,*) 'M_SETDBG:',LEV
      IF (DBgpau) READ(*, *)

   END SUBROUTINE m_setdbg


   SUBROUTINE m_actscn(Mkfils, Cscen, Wdmfl, Msgfl, Retcod)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Mkfils
      CHARACTER(*), INTENT(IN) :: Cscen
      INTEGER, INTENT(IN), DIMENSION(4) :: Wdmfl
      INTEGER, INTENT(IN) :: Msgfl
      INTEGER, INTENT(OUT) :: Retcod
      !
      ! Local variable declarations
      !
      INTEGER :: i, iopt, j, l, len, loclfg, luciu, tmkfil, tret
      LOGICAL :: lflag
      CHARACTER(80) :: m
      CHARACTER(240) :: s
      EXTERNAL filclo, filset, filtsf, hdmes3, interp, wdflcl
      !
      ! End of declarations
      !

      tmkfil = Mkfils

      i = 7 !debug
      WRITE(s, *) "M_ACTSCN:entry:", Cscen, Wdmfl(1), Msgfl
      l = len_trim(s)
      CALL updatestatusx(i, l, s)
      IF (DBglev > 0) THEN
         WRITE(99, *) s
         IF (DBgpau) READ(*, *)
      END IF

      ! avoid some lahey math errors
      lflag = .TRUE.
      !          CALL INVALOP (LFLAG)
      !          CALL UNDFL (LFLAG)
      !          CALL OVEFL (LFLAG)    dangerous to avoid these
      !          CALL DVCHK (LFLAG)

      Retcod = 0
      DO l = 1, 4
         IF (Wdmfl(l) > 0) THEN
            WDm(l)%fun = Wdmfl(l)
            INQUIRE(UNIT = Wdmfl(l), NAME=WDm(l)%nam)
            i = 7 !debug
            WRITE(s, 99001) "M_ACTSCN:WDMFL:", WDm(l)%fun, trim(WDm(l)%nam)
            len = len_trim(s)
            CALL updatestatusx(i, len, s)
            IF (DBglev > 0) THEN
               WRITE(99, *) s
               IF (DBgpau) READ(*, *)
            END IF
         END IF
      END DO

      MSg%fun = Msgfl
      INQUIRE(UNIT = Msgfl, NAME=MSg%nam)
      i = 7 !debug
      WRITE(s, 99001) "M_ACTSCN:MSGFL:", MSg%fun, trim(MSg%nam)
      l = len_trim(s)
      CALL updatestatusx(i, l, s)
      IF (DBglev > 0) THEN
         WRITE(99, *) s
         IF (DBgpau) READ(*, *)
      END IF

      UCi%fun = 10
      UCi%nam = Cscen // ".UCI"

      i = 7 !debug
      WRITE(s, 99001) "M_ACTSCN:UCIFL:", UCi%fun, trim(UCi%nam)
      l = len_trim(s)
      CALL updatestatusx(i, l, s)
      IF (DBglev > 0) THEN
         WRITE(99, *) s
         IF (DBgpau) READ(*, *)
      END IF

      OPEN(UNIT = UCi%fun, FILE=UCi%nam, STATUS="OLD", ERR=100)

      i = 7 !debug
      WRITE(s, *) "M_ACTSCN:about to call FILSET"
      l = len_trim(s)
      CALL updatestatusx(i, l, s)

      IF (WDm(1)%fun > 0) THEN
         !coming from local call, not remote
         loclfg = 1
      ELSE
         loclfg = 0
      END IF

      FIles = I0
      FIles(15) = MSg%fun
      FIles(11) = WDm(1)%fun
      FIles(12) = WDm(2)%fun
      FIles(13) = WDm(3)%fun
      FIles(14) = WDm(4)%fun

      IF (tmkfil == -3) THEN
         !           special case, dont open files
         luciu = -1 * UCi%fun
      ELSE
         luciu = UCi%fun
      END IF

      i = 0
      DO
         i = i + 1
         CALL filset(MSg%fun, luciu, WDm(1)%fun, FIles, ECount, Retcod)
         !keep trying-file from prev process may not have closed
         IF (Retcod == 0 .OR. i >= 1000000) THEN

            WDm(1)%fun = FIles(11)
            WDm(2)%fun = FIles(12)
            WDm(3)%fun = FIles(13)
            WDm(4)%fun = FIles(14)

            i = 7
            !debug
            WRITE(s, *) "M_ACTSCN:back from FILSET", Retcod
            l = len_trim(s)
            CALL updatestatusx(i, l, s)
            IF (DBglev > 0) THEN
               WRITE(99, *) s
               IF (DBgpau) READ(*, *)
            END IF

            DO i = 1, 4
               IF (WDm(i)%fun > 0) THEN
                  INQUIRE(UNIT = WDm(i)%fun, NAME=WDm(i)%nam, ERR=100)
                  j = 7
                  !debug
                  WRITE(s, 99001) "M_ACTSCN:WDMFL:", WDm(i)%fun, trim(WDm(i)%nam)
                  l = len_trim(s)
                  CALL updatestatusx(j, l, s)
               END IF
            END DO

            ECh%fun = FIles(1)
            INQUIRE(UNIT = ECh%fun, NAME=ECh%nam, ERR=100)
            i = 7
            !debug
            WRITE(s, 99001) "M_ACTSCN:ECHFL:", ECh%fun, trim(ECh%nam)
            l = len_trim(s)
            CALL updatestatusx(i, l, s)
            IF (DBglev > 0) THEN
               WRITE(99, *) s
               IF (DBgpau) READ(*, *)
            END IF

            IF (Retcod == 0) THEN
               iopt = 10
               IF (tmkfil < -1) THEN
                  CALL hdmes3(iopt, "HSPF")
               ELSE IF (tmkfil > -1) THEN
                  CALL hdmes3(iopt, "GenScnActivate HSPF")
               END IF

               IF (tmkfil/=-1) THEN
                  IF (tmkfil < 0) tmkfil = 0
                  i = 7
                  !debug
                  WRITE(s, *) "M_ACTSCN:abt 2call INTERP", I0, FIles
                  l = len_trim(s)
                  CALL updatestatusx(i, l, s)
                  IF (DBglev > 1) THEN
                     WRITE(99, *) s
                     IF (DBgpau) READ(*, *)
                  END IF

                  m = "before calling INTERP"
                  CALL m_filsta(m)

                  CALL interp(I0, tmkfil, FIles, UNit_flg, Retcod)

                  i = 7
                  !debug
                  WRITE(s, *) "M_ACTSCN:back from INTERP", Retcod
                  l = len_trim(s)
                  CALL updatestatusx(i, l, s)
               ELSE
                  i = 7
                  !debug
                  WRITE(s, *) "M_ACTSCN:skip INTERP"
                  l = len_trim(s)
                  CALL updatestatusx(i, l, s)
               END IF

               IF (DBglev > 0) THEN
                  WRITE(99, *) s
                  IF (DBgpau) READ(*, *)
               END IF

               m = "before File Closing in M_ACTSCN"
               CALL m_filsta(m)

               iopt = 99
               CALL hdmes3(iopt, " ")
               ! hide status

            END IF

            CLOSE(UNIT = UCi%fun)
            ! close users input file
            CALL filclo
            ! close all files except wdm files
            CALL filtsf
            ! close and reopen any feq tsf files

            m = "before WDM closing in M_ACTSCN"
            CALL m_filsta(m)

            IF (loclfg == 0) THEN
               !coming from remote call
               DO i = 1, 4
                  IF (WDm(i)%fun > 0) THEN
                     !CLOSE(WDM(I)%FUN)
                     WRITE(m, *) "about to close ", WDm(i)%fun
                     CALL m_filsta(m)
                     CALL wdflcl(WDm(i)%fun, tret)
                     WDm(i)%fun = 0
                     WDm(i)%nam = ""
                     m = "after one WDM closing in M_ACTSCN"
                     CALL m_filsta(m)
                  END IF
               END DO
            END IF

            m = "at end of File Closing in M_ACTSCN"
            CALL m_filsta(m)

            i = 7
            !debug
            WRITE(s, *) "M_ACTSCN:exit ", Retcod
            l = len_trim(s)
            CALL updatestatusx(i, l, s)
            IF (DBglev > 0) THEN
               WRITE(99, *) s
               IF (DBgpau) READ(*, *)
            END IF

            RETURN
         END IF
      END DO

      100 i = 7 !debug
      WRITE(s, *) "M_ACTSCN:got to ERR 10"
      l = len_trim(s)
      CALL updatestatusx(i, l, s)
      IF (DBglev > 0) THEN
         WRITE(99, *) s
         IF (DBgpau) READ(*, *)
      END IF

      Retcod = -1

      99001 FORMAT(1X, A, I3, 1X, A)

   END SUBROUTINE m_actscn


   SUBROUTINE m_simscn(Retcod)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(OUT) :: Retcod
      !
      ! Local variable declarations
      !
      INTEGER :: i, l, loclfg, tret
      CHARACTER(80) :: m
      CHARACTER(240) :: s
      EXTERNAL filset, hspf, wdflcl
      !
      ! End of declarations
      !

      99001 FORMAT(1X, A, I3, 1X, A)

      i = 7 !debug
      WRITE(s, *) "M_SIMSCN:entry:", trim(ECh%nam)
      l = len_trim(s)
      CALL updatestatusx(i, l, s)
      IF (DBglev > 0) THEN
         WRITE(*, *) s
         IF (DBgpau) READ(*, *)
      END IF

      m = "before FILSET in M_SIMSCN"
      CALL m_filsta(m)
      i = 7 !debug
      WRITE(s, *) "M_SIMSCN:about to call FILSET", MSg%fun, UCi%fun, WDm(1)%fun, WDm(2)%fun, &
            & WDm(3)%fun, WDm(4)%fun
      l = len_trim(s)
      CALL updatestatusx(i, l, s)

      OPEN(UNIT = UCi%fun, FILE=UCi%nam, STATUS="OLD", ERR=100)

      IF (WDm(1)%fun > 0) THEN
         !coming from local call, not remote
         loclfg = 1
      ELSE
         loclfg = 0
      END IF

      FIles = 0
      FIles(15) = MSg%fun
      FIles(11) = WDm(1)%fun
      FIles(12) = WDm(2)%fun
      FIles(13) = WDm(3)%fun
      FIles(14) = WDm(4)%fun

      i = 0
      DO
         i = i + 1
         CALL filset(MSg%fun, UCi%fun, WDm(1)%fun, FIles, ECount, Retcod)
         !keep trying-file from prev process may not have closed
         IF (i >= 1000000 .OR. Retcod == 0) THEN

            WDm(1)%fun = FIles(11)
            WDm(2)%fun = FIles(12)
            WDm(3)%fun = FIles(13)
            WDm(4)%fun = FIles(14)

            m = "at end of FilSet in M_SIMSCN"
            CALL m_filsta(m)

            i = 7
            !debug
            WRITE(s, *) "M_SIMSCN:about to call HSPF", FIles
            l = len_trim(s)
            CALL updatestatusx(i, l, s)
            IF (DBglev > 0) THEN
               WRITE(*, *) s
               IF (DBgpau) READ(*, *)
            END IF

            ! proceed to run model
            CALL hspf(FIles, Retcod)
            ! simulation complete

            m = "before WDM closing in M_SIMSCN"
            CALL m_filsta(m)

            IF (loclfg == 0) THEN
               !calling from remote
               DO i = 1, 4
                  IF (WDm(i)%fun > 0) THEN
                     WRITE(m, *) "about to close ", WDm(i)%fun
                     CALL m_filsta(m)

                     CALL wdflcl(WDm(i)%fun, tret)
                     IF (tret/=0) THEN
                        WRITE(s, *) "M_SIMSCN:CLOSED WDM ", WDm(i)%fun, tret
                        l = len_trim(s)
                        CALL updatestatusx(i, l, s)
                     END IF

                     WDm(i)%fun = 0
                     WDm(i)%nam = ""
                     m = "after one WDM closing in M_SIMSCN"
                     CALL m_filsta(m)
                  END IF
               END DO
            END IF
            CLOSE(UNIT = UCi%fun)
            ! close users input file

            i = 7
            !debug
            WRITE(s, *) "M_SIMSCN:back from HSPF with", Retcod
            l = len_trim(s)
            CALL updatestatusx(i, l, s)
            IF (DBglev > 0) THEN
               WRITE(*, *) s
               IF (DBgpau) READ(*, *)
            END IF

            m = "at end of File Closing in M_SIMSCN"
            CALL m_filsta(m)

            RETURN
         END IF
      END DO

      100 i = 7 !debug
      WRITE(s, *) "M_ACTSCN:got to ERR 10"
      l = len_trim(s)
      CALL updatestatusx(i, l, s)
      IF (DBglev > 0) THEN
         WRITE(99, *) s
         IF (DBgpau) READ(*, *)
      END IF

      Retcod = -1

   END SUBROUTINE m_simscn


   SUBROUTINE m_globlk(Sdate, Edate, Outlev, Spout, Runfg, Emfg, Ihmfg, Info)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(OUT), DIMENSION(5) :: Sdate
      INTEGER, INTENT(OUT), DIMENSION(5) :: Edate
      INTEGER, INTENT(OUT) :: Outlev
      INTEGER, INTENT(OUT) :: Spout
      INTEGER, INTENT(OUT) :: Runfg
      INTEGER, INTENT(OUT) :: Emfg
      INTEGER, INTENT(OUT) :: Ihmfg
      INTEGER, INTENT(OUT), DIMENSION(80) :: Info
      !
      ! Local variable declarations
      !
      INTEGER, DIMENSION(5) :: edatim, sdatim
      INTEGER :: l, resmfg, runmin
      CHARACTER(80) :: rninfo
      INTEGER, DIMENSION(10) :: sedat
      EXTERNAL globlk
      !
      ! End of declarations
      !

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_GLOBLK:entry", MSg%fun, ECount, I0
         IF (DBgpau) READ(*, *)
      END IF
      CALL globlk(I0, MSg%fun, I0, ECount, sedat, sdatim, edatim, runmin, Outlev, Spout, resmfg, &
            & Runfg, Emfg, rninfo, Ihmfg)
      IF (DBglev > 0) THEN
         WRITE(*, *) "M_GLOBLK:back ", ECount, Outlev, runmin
         IF (DBgpau) READ(*, *)
      END IF
      DO l = 1, 5
         Sdate(l) = sedat(l)
         Edate(l) = sedat(l + 5)
      END DO
      DO l = 1, 80
         Info(l) = ichar(rninfo(l:l))
      END DO

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_GLOBLK:exit"
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_globlk


   !newaqt:scnutl
   SUBROUTINE m_gtnxkw(Init, Id, Ikwd, Kwdfg, Contfg, Retid)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Init
      INTEGER, INTENT(IN) :: Id
      INTEGER, INTENT(OUT), DIMENSION(12) :: Ikwd
      INTEGER, INTENT(OUT) :: Kwdfg
      INTEGER, INTENT(OUT) :: Contfg
      INTEGER, INTENT(OUT) :: Retid
      !
      ! Local variable declarations
      !
      CHARACTER(12) :: ckwd
      INTEGER :: l
      EXTERNAL gtnxkw
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_GTNXKW:entry", Init, Id
         IF (DBgpau) READ(*, *)
      END IF

      IF (MSg%fun > 0) THEN
         CALL gtnxkw(MSg%fun, Init, Id, ckwd, Kwdfg, Contfg, Retid)
      ELSE
         WRITE(*, *) "SCENMOD:M_GTNXKW:no message file open"
         ckwd = ""
         Kwdfg = 0
         Contfg = 0
         Retid = 0
      END IF
      DO l = 1, 12
         Ikwd(l) = ichar(ckwd(l:l))
      END DO

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_GTNXKW:exit ", Kwdfg, Contfg, Retid
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_gtnxkw


   !newaqt:scnutl
   SUBROUTINE m_xblock(Blkno, Init, Retkey, Ibuff, Retcod)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Blkno
      INTEGER, INTENT(IN) :: Init
      INTEGER, INTENT(OUT) :: Retkey
      INTEGER, INTENT(OUT), DIMENSION(80) :: Ibuff
      INTEGER, INTENT(OUT) :: Retcod
      !
      ! Local variable declarations
      !
      CHARACTER(80) :: cbuff
      INTEGER :: l
      EXTERNAL xblock
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_XBLOCK:entry", Blkno, Init
         IF (DBgpau) READ(*, *)
      END IF

      CALL xblock(Blkno, Init, Retkey, cbuff, Retcod)
      DO l = 1, 80
         Ibuff(l) = ichar(cbuff(l:l))
      END DO
      !WRITE(*,*) 'SCENMOD:M_XBLOCK: ',RETCOD,CBUFF

   END SUBROUTINE m_xblock


   !newaqt:scnutl
   SUBROUTINE m_xblockex(Blkno, Init, Retkey, Ibuff, Rectyp, Retcod)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Blkno
      INTEGER, INTENT(IN) :: Init
      INTEGER, INTENT(INOUT) :: Retkey
      INTEGER, INTENT(OUT), DIMENSION(80) :: Ibuff
      INTEGER, INTENT(OUT) :: Rectyp
      INTEGER, INTENT(OUT) :: Retcod
      !
      ! Local variable declarations
      !
      CHARACTER(80) :: cbuff
      INTEGER :: l
      EXTERNAL xblockex
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_XBLOCKEX:entry", Blkno, Init
         IF (DBgpau) READ(*, *)
      END IF

      CALL xblockex(Blkno, Init, Retkey, cbuff, Rectyp, Retcod)
      DO l = 1, 80
         Ibuff(l) = ichar(cbuff(l:l))
      END DO
      !WRITE(*,*) 'SCENMOD:M_XBLOCKEX: ',RETCOD,CBUFF

   END SUBROUTINE m_xblockex


   !newaqt:scnutl
   SUBROUTINE m_xtable(Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Ibuff, Retcod)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Omcode
      INTEGER, INTENT(IN) :: Tabno
      INTEGER, INTENT(IN) :: Uunits
      INTEGER, INTENT(IN) :: Init
      INTEGER, INTENT(IN) :: Addfg
      INTEGER, INTENT(IN) :: Occur
      INTEGER, INTENT(OUT) :: Retkey
      INTEGER, INTENT(OUT), DIMENSION(80) :: Ibuff
      INTEGER, INTENT(OUT) :: Retcod
      !
      ! Local variable declarations
      !
      CHARACTER(80) :: cbuff
      INTEGER :: l
      EXTERNAL xtable
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_XTABLE:entry", Omcode, Tabno, Uunits, Init
         IF (DBgpau) READ(*, *)
      END IF

      IF (MSg%fun > 0) THEN
         CALL xtable(MSg%fun, Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, cbuff, Retcod)
      ELSE
         WRITE(*, *) "SCENMOD:M_XTABLE:no message file open"
         cbuff = ""
         Retkey = 0
         Retcod = -999
      END IF
      DO l = 1, 80
         Ibuff(l) = ichar(cbuff(l:l))
      END DO

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_XTABLE:exit ", Retcod, trim(cbuff)
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_xtable


   !newaqt:scnutl
   SUBROUTINE m_xtableex(Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Ibuff, Rectyp, Retcod)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Omcode
      INTEGER, INTENT(IN) :: Tabno
      INTEGER, INTENT(IN) :: Uunits
      INTEGER, INTENT(IN) :: Init
      INTEGER, INTENT(IN) :: Addfg
      INTEGER, INTENT(IN) :: Occur
      INTEGER, INTENT(INOUT) :: Retkey
      INTEGER, INTENT(OUT), DIMENSION(80) :: Ibuff
      INTEGER, INTENT(OUT) :: Rectyp
      INTEGER, INTENT(OUT) :: Retcod
      !
      ! Local variable declarations
      !
      CHARACTER(80) :: cbuff
      INTEGER :: l
      EXTERNAL xtableex
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_XTABLEEX:entry", Omcode, Tabno, Uunits, Init
         IF (DBgpau) READ(*, *)
      END IF

      IF (MSg%fun > 0) THEN
         CALL xtableex(MSg%fun, Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, cbuff, Rectyp, &
               & Retcod)
      ELSE
         WRITE(*, *) "SCENMOD:M_XTABLE:no message file open"
         cbuff = ""
         Retkey = 0
         Rectyp = 0
         Retcod = -999
      END IF
      DO l = 1, 80
         Ibuff(l) = ichar(cbuff(l:l))
      END DO

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_XTABLEEX:exit ", Retcod, trim(cbuff)
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_xtableex


   !newaqt:scnutl
   SUBROUTINE m_xtinfo(Omcode, Tnum, Uunits, Chkest, Lnflds, Lscol, Lflen, Ilftyp, Lapos, Limin, &
         & Limax, Lidef, Lrmin, Lrmax, Lrdef, Lnmhdr, Ihdrbuf, Ifdnam, Isect, Irept, &
         & Retcod)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Omcode
      INTEGER, INTENT(IN) :: Tnum
      INTEGER, INTENT(IN) :: Uunits
      INTEGER, INTENT(IN) :: Chkest
      INTEGER, INTENT(OUT) :: Lnflds
      INTEGER, INTENT(OUT), DIMENSION(30) :: Lscol
      INTEGER, INTENT(OUT), DIMENSION(30) :: Lflen
      INTEGER, INTENT(OUT), DIMENSION(30) :: Ilftyp
      INTEGER, INTENT(OUT), DIMENSION(30) :: Lapos
      INTEGER, INTENT(OUT), DIMENSION(30) :: Limin
      INTEGER, INTENT(OUT), DIMENSION(30) :: Limax
      INTEGER, INTENT(OUT), DIMENSION(30) :: Lidef
      REAL, INTENT(OUT), DIMENSION(30) :: Lrmin
      REAL, INTENT(OUT), DIMENSION(30) :: Lrmax
      REAL, INTENT(OUT), DIMENSION(30) :: Lrdef
      INTEGER, INTENT(OUT) :: Lnmhdr
      INTEGER, INTENT(OUT), DIMENSION(78, 10) :: Ihdrbuf
      INTEGER, INTENT(OUT), DIMENSION(12, 30) :: Ifdnam
      INTEGER, INTENT(OUT) :: Isect
      INTEGER, INTENT(OUT) :: Irept
      INTEGER, INTENT(OUT) :: Retcod
      !
      ! Local variable declarations
      !
      CHARACTER(1), DIMENSION(78, 10) :: hdrbuf
      INTEGER :: i, j, sclu, sgrp
      CHARACTER(1), DIMENSION(30) :: lftyp
      CHARACTER(1), DIMENSION(12, 30) :: lpname
      CHARACTER(8) :: ltmp
      EXTERNAL wmsgpn, wmsgtx, xclugp
      !
      ! End of declarations
      !

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_XTINFO:entry", Omcode, Tnum, Uunits
         IF (DBgpau) READ(*, *)
      END IF

      CALL xclugp(MSg%fun, Omcode, Tnum, Uunits, Chkest, sclu, sgrp, Isect, Irept, Retcod)
      IF (DBglev > 0) THEN
         WRITE(*, *) "M_XTINFO:after XCLUGP", Retcod, sclu, sgrp
         IF (DBgpau) READ(*, *)
      END IF
      IF (sgrp == 0 .AND. Retcod == 0) Retcod = 2
      IF (Retcod == 0) THEN
         CALL wmsgtx(MSg%fun, sclu, sgrp, Lnflds, Lscol, Lflen, lftyp, Lapos, Limin, Limax, Lidef, &
               & Lrmin, Lrmax, Lrdef, Lnmhdr, hdrbuf, Retcod)
         lpname = ""
         CALL wmsgpn(MSg%fun, sclu, sgrp, lpname)
         IF (DBglev > 0) THEN
            WRITE(*, *) "M_XTINFO:after WMSGTX", Retcod, Lnflds, Lnmhdr
            IF (DBgpau) READ(*, *)
         END IF
      END IF

      DO i = 1, 30
         Ilftyp(i) = ichar(lftyp(i))
         DO j = 1, 12
            Ifdnam(j, i) = ichar(lpname(j, i))
         END DO
      END DO
      DO i = 1, 10
         DO j = 1, 78
            Ihdrbuf(j, i) = ichar(hdrbuf(j, i))
         END DO
      END DO

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_XTINFO:exit ", Retcod
         IF (DBglev > 1) THEN
            WRITE(*, *) "         NFLDS", Lnflds
            DO i = 1, Lnflds
               WRITE(ltmp, "(8A1)")(lpname(j, i), j = 1, 12)
               WRITE(*, *) "      ", ltmp, " ", lftyp(i), Lscol(i), Lflen(i)
            END DO
            IF (DBglev > 2) THEN
               DO i = Lnflds + 1, 30
                  WRITE(ltmp, "(8A1)")(lpname(j, i), j = 1, 12)
                  WRITE(*, *) "      ", ltmp, " ", lftyp(i), Lscol(i), Lflen(i)
               END DO
            END IF
         END IF
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_xtinfo


   !adwdm:ztwdmf:wmsgtw
   SUBROUTINE m_wmsgtw(Id, Iwinam)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Id
      INTEGER, INTENT(OUT), DIMENSION(*) :: Iwinam
      !
      ! Local variable declarations
      !
      INTEGER :: i
      CHARACTER(48) :: winam
      EXTERNAL wmsgtw
      !
      ! End of declarations
      !

      CALL wmsgtw(Id, winam)
      DO i = 1, 48
         Iwinam(i) = ichar(winam(i:i))
      END DO
   END SUBROUTINE m_wmsgtw


   !adwdm:ztwdmf:wmsgth
   SUBROUTINE m_wmsgth(Ghelp, Fhelp)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(OUT) :: Ghelp
      INTEGER, INTENT(OUT), DIMENSION(64) :: Fhelp
      EXTERNAL wmsgth
      !
      ! End of declarations
      !

      CALL wmsgth(Ghelp, Fhelp)
   END SUBROUTINE m_wmsgth


   !newaqt:scnutl
   SUBROUTINE m_delscn(Cscen)
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Cscen
      !
      ! Local variable declarations
      !
      CHARACTER(8) :: lscen
      EXTERNAL delscn
      !
      ! End of declarations
      !

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_DELSCN:entry:", trim(Cscen)
         IF (DBgpau) READ(*, *)
      END IF

      lscen = Cscen
      CALL delscn(MSg%fun, lscen)

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_DELSCN:exit"
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_delscn


   !newaqt:scnutl
   SUBROUTINE m_copscn(Dsnid, Relabs, Cascn, Cnscn)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Dsnid
      INTEGER, INTENT(IN) :: Relabs
      CHARACTER(*), INTENT(IN) :: Cascn
      CHARACTER(*), INTENT(IN) :: Cnscn
      !
      ! Local variable declarations
      !
      CHARACTER(8) :: lascn, lnscn
      EXTERNAL copscn
      !
      ! End of declarations
      !

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_COPSCN:entry:", trim(Cascn)
         WRITE(*, *) "               ", trim(Cnscn), Dsnid, Relabs
         IF (DBgpau) READ(*, *)
      END IF

      lascn = Cascn
      lnscn = Cnscn

      CALL copscn(lascn, lnscn, Dsnid, Relabs)

      UCi%nam = Cnscn // ".UCI"

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_COPSCN:exit"
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_copscn


   !newaqt:scnutl
   SUBROUTINE m_newfil(Cascn, Cnscn)
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Cascn
      CHARACTER(*), INTENT(IN) :: Cnscn
      !
      ! Local variable declarations
      !
      CHARACTER(8) :: lascn, lnscn
      EXTERNAL newfil
      !
      ! End of declarations
      !

      lascn = Cascn
      lnscn = Cnscn

      CALL newfil(lascn, lnscn)

      UCi%nam = Cnscn // ".UCI"

   END SUBROUTINE m_newfil


   !newaqt:scnutl
   SUBROUTINE m_newdsn(Wdmid, Odsn, Ndsn)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Wdmid
      INTEGER, INTENT(IN) :: Odsn
      INTEGER, INTENT(IN) :: Ndsn
      EXTERNAL newdsn
      !
      ! End of declarations
      !

      CALL newdsn(3, Wdmid, Odsn, Ndsn)

   END SUBROUTINE m_newdsn


   !newaqt:scnutl
   SUBROUTINE m_ucisav
      EXTERNAL tsdscl, ucisav
      !
      ! End of declarations
      !

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_UCISAV:entry:", trim(UCi%nam), UCi%fun
         IF (DBgpau) READ(*, *)
      END IF

      OPEN(UNIT = UCi%fun, FILE=UCi%nam) ! open uci file

      CALL ucisav(UCi%fun)

      CLOSE(UNIT = UCi%fun) ! close uci file

      CALL tsdscl(MSg%fun, 1, 1)

      IF (DBglev > 0) THEN
         WRITE(*, *) "M_UCISAV:exit"
         IF (DBgpau) READ(*, *)
      END IF

   END SUBROUTINE m_ucisav


   !hspf:hiouci
   SUBROUTINE m_repuci(Key, Cbuff)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Key
      CHARACTER(*), INTENT(IN) :: Cbuff
      !
      ! Local variable declarations
      !
      CHARACTER(80) :: cbuff80
      EXTERNAL repuci
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_REPUCI:entry", Key, trim(Cbuff)
         IF (DBgpau) READ(*, *)
      END IF

      cbuff80 = Cbuff
      CALL repuci(Key, cbuff80)

   END SUBROUTINE m_repuci


   !hspf:hiouci
   SUBROUTINE m_deluci(Key)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Key
      EXTERNAL deluci
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_DELUCI:entry", Key
         IF (DBgpau) READ(*, *)
      END IF

      CALL deluci(Key)

   END SUBROUTINE m_deluci


   !hspf:hiouci
   SUBROUTINE m_putuci(Key, Type, Cbuff)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Key
      INTEGER, INTENT(IN) :: Type
      CHARACTER(*), INTENT(IN) :: Cbuff
      !
      ! Local variable declarations
      !
      CHARACTER(80) :: cbuff80
      EXTERNAL putuci
      !
      ! End of declarations
      !

      IF (DBglev > 1) THEN
         WRITE(*, *) "M_PUTUCI:entry", Key, Type, trim(Cbuff)
         IF (DBgpau) READ(*, *)
      END IF

      cbuff80 = Cbuff

      CALL putuci(cbuff80, Type, Key)

   END SUBROUTINE m_putuci


   !newaqt:hget
   SUBROUTINE m_hgeti(Itmnam, Idno, Ival)
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Itmnam
      INTEGER, INTENT(IN) :: Idno
      INTEGER, INTENT(OUT) :: Ival
      EXTERNAL hgeti
      !
      ! End of declarations
      !

      IF (DBglev > 0) WRITE(*, *) "M_HGETI", Itmnam, Idno

      CALL hgeti(Itmnam, Idno, Ival)

   END SUBROUTINE m_hgeti


   !newaqt:hget
   SUBROUTINE m_hputc(Itmnam, Idno, Ctxt)
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Itmnam
      INTEGER, INTENT(IN) :: Idno
      CHARACTER(*), INTENT(IN) :: Ctxt
      EXTERNAL hputc
      !
      ! End of declarations
      !

      CALL hputc(Itmnam, Idno, Ctxt)

   END SUBROUTINE m_hputc


   !newaqt:hget
   SUBROUTINE m_hgetc(Itmnam, Idno, Ictxt)
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Itmnam
      INTEGER, INTENT(IN) :: Idno
      INTEGER, INTENT(OUT), DIMENSION(*) :: Ictxt
      !
      ! Local variable declarations
      !
      CHARACTER(80) :: ctxt
      INTEGER :: l
      EXTERNAL hgetc
      !
      ! End of declarations
      !

      IF (DBglev > 0) WRITE(*, *) "M_HGETC", Itmnam, Idno

      CALL hgetc(Itmnam, Idno, ctxt)

      DO l = 1, 80
         Ictxt(l) = ichar(ctxt(l:l))
      END DO

   END SUBROUTINE m_hgetc


   !newaqt:ucibat
   SUBROUTINE m_gtins(Init, Idno, Rorb, Ictxt, Rarea)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Init
      INTEGER, INTENT(IN) :: Idno
      INTEGER, INTENT(IN) :: Rorb
      INTEGER, INTENT(OUT), DIMENSION(*) :: Ictxt
      REAL, INTENT(OUT) :: Rarea
      !
      ! Local variable declarations
      !
      CHARACTER(10) :: ctxt
      INTEGER :: l
      EXTERNAL gtins
      !
      ! End of declarations
      !

      IF (DBglev > 0) WRITE(*, *) "M_GTINS", Idno, Rorb

      CALL gtins(Init, Idno, Rorb, ctxt, Rarea)

      DO l = 1, 10
         Ictxt(l) = ichar(ctxt(l:l))
      END DO

   END SUBROUTINE m_gtins


   !newaqt:ucibat
   SUBROUTINE m_pbmpar(Cin, Inid, Rarea, Cout, Outid, Retcod)
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Cin
      INTEGER, INTENT(IN) :: Inid
      REAL, INTENT(IN) :: Rarea
      CHARACTER(*), INTENT(IN) :: Cout
      INTEGER, INTENT(IN) :: Outid
      INTEGER, INTENT(OUT) :: Retcod
      EXTERNAL pbmpar
      !
      ! End of declarations
      !

      IF (DBglev > 0) WRITE(*, *) "M_PBMPAR", Cin, Inid, Rarea, Cout, Outid

      CALL pbmpar(Cin, Inid, Rarea, Cout, Outid, Retcod)

   END SUBROUTINE m_pbmpar


   !newaqt:ucibat
   SUBROUTINE m_delbmp(Bmpid)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Bmpid
      EXTERNAL delbmp
      !
      ! End of declarations
      !

      IF (DBglev > 0) WRITE(*, *) "M_DELBMP", Bmpid

      CALL delbmp(Bmpid)

   END SUBROUTINE m_delbmp


   SUBROUTINE m_msgunit(Msgfl)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Msgfl
      !
      ! End of declarations
      !

      MSg%fun = Msgfl

   END SUBROUTINE m_msgunit


   SUBROUTINE m_filsta(Msg)
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Msg
      !
      ! Local variable declarations
      !
      CHARACTER(128) :: a, f, m, s, w
      CHARACTER(8) :: c, d
      INTEGER :: i, j, k, l
      LOGICAL :: o
      !
      ! End of declarations
      !

      !write(*,*) 'FILSTA:' // TRIM(MSG)

      j = 7
      s = "File Status at " // trim(Msg)
      l = len_trim(s)
      CALL updatestatusx(j, l, s)

      DO i = 1, 200
         IF (i/=5 .AND. i/=6) THEN
            INQUIRE(i, OPENED=o)
         ELSE !avoid opening nasty dos box!
            o = .FALSE.
         END IF
         IF (o) THEN
            INQUIRE(i, NAME=f, ACCESS=a, FORM=m, RECL=k, READWRITE=w)
            WRITE(c, "(I3)") i
            WRITE(d, "(I5)") k
            s = "  unit " // trim(c) // " file " // trim(f) // " is open, access:" // trim(a) &
                  // " form:" // &
                  & trim(m) // " r/w:" // trim(w) // " recl:" // trim(d)
            l = len_trim(s)
            CALL updatestatusx(j, l, s)
         END IF
      END DO

   END SUBROUTINE m_filsta


   SUBROUTINE m_set_driver(Integ_flag, Integ_timestep, Integ_filename)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Integ_flag
      REAL, INTENT(IN) :: Integ_timestep
      CHARACTER(256), INTENT(IN) :: Integ_filename
      !
      ! End of declarations
      !

      MOd_integ_flag = Integ_flag
      MOd_integ_timestep = Integ_timestep
      MOd_integ_filename = Integ_filename
      !write(99,*) 'in m_set_driver ', INTEG_FLAG,INTEG_timestep

   END SUBROUTINE m_set_driver


   SUBROUTINE sync_time(Delt, Opst, Opnd, Opntab, Exupfg, Extwid)
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Opnd
      INTEGER, INTENT(IN) :: Delt
      INTEGER, INTENT(IN) :: Opst
      INTEGER, INTENT(IN), DIMENSION(20, Opnd) :: Opntab
      INTEGER, INTENT(OUT) :: Exupfg
      INTEGER, INTENT(OUT) :: Extwid
      !
      ! Local variable declarations
      !
      INTEGER :: addr, binadd, binu, clen1, clen2, clen3, i, iv, ix, j, lfil, offset, record
      CHARACTER(128) :: binnam, cstr
      INTEGER, DIMENSION(4, 1) :: ival
      INTEGER, DIMENSION(4), SAVE :: mxsub, varadd, vartyp
      INTEGER, SAVE :: nvlib
      REAL, DIMENSION(4, 12) :: rval
      CHARACTER(512) :: updstr
      CHARACTER(6), DIMENSION(4), SAVE :: varnam
      INTEGER, DIMENSION(4) :: vlen
      CHARACTER(256), DIMENSION(4) :: vstr
      EXTERNAL gtosvi, gtosvr
      !
      ! End of declarations
      !

      DATA nvlib/4/
      DATA varnam/"LZS   ", "VLEFG ", "LZETP ", "LZETPM"/
      DATA varadd/864, 366, 881, 626/
      DATA vartyp/3, 2, 3, 3/
      DATA mxsub/1, 1, 1, 12/

      Exupfg = MOd_integ_flag
      Extwid = MOd_integ_timestep * 1440.0 / Delt
      !write(99,*) 'in sync_time ', delt,exupfg,extwid

      lfil = 11
      OPEN(lfil, FILE=MOd_integ_filename, ERR=99999)

      !look through all operations for simulation modules
      DO i = Opst, Opnd
         IF (Opntab(4, i) <= 3) THEN
            !found a perlnd, implnd, or rchres

            !we can assume BINU fits within first record
            !second arg is address of binu(1)
            IF (Opntab(4, i) <= 2) THEN
               !perlnd or implnd
               binadd = 49
            ELSE
               !rchres
               binadd = 48
            END IF
            CALL gtosvi(Opntab(7, i), binadd, binu)
            INQUIRE(binu, NAME=binnam, ERR=20)

            !report this file name to the driver
            WRITE(cstr, "(A4,A2,1X,I4,1X)") Opntab(1, i), Opntab(2, i), Opntab(3, i)
            clen2 = len_trim(binnam)
            clen1 = len_trim(cstr)
            IF (Opntab(4, i) == 1) THEN
               !perlnd
               DO iv = 1, nvlib
                  DO ix = 1, mxsub(iv)
                     addr = varadd(iv) + ix - 1
                     record = int(addr / 500)
                     offset = addr - 500 * record
                     record = record + Opntab(7, i)
                     IF (vartyp(iv) == 2) THEN
                        CALL gtosvi(record, offset, ival(iv, ix))
                     ELSE IF (vartyp(iv) == 3) THEN
                        CALL gtosvr(record, offset, rval(iv, ix))
                     END IF
                  END DO
                  IF (vartyp(iv) == 2) THEN
                     WRITE(vstr(iv), "(A6,1X,20I10)") varnam(iv), (ival(iv, ix), ix = 1, mxsub(iv))
                  ELSE IF (vartyp(iv) == 3) THEN
                     WRITE(vstr(iv), "(A6,1X,20(1PE12.4,1X))") varnam(iv), &
                           & (rval(iv, ix), ix = 1, mxsub(iv))
                  END IF
                  vlen(iv) = len_trim(vstr(iv)) + 1
                  vstr(iv)(vlen(iv):vlen(iv)) = " "
               END DO
               WRITE(updstr, *) "(HSPF BINOUT_ID ", (cstr(j:j), j = 1, clen1), " ", &
                     & (binnam(j:j), j = 1, clen2), " "
               clen3 = len_trim(updstr) + 1
               DO iv = 1, nvlib
                  DO j = 1, vlen(iv)
                     clen3 = clen3 + 1
                     updstr(clen3:clen3) = vstr(iv)(j:j)
                  END DO
               END DO
               clen3 = clen3 + 1
               updstr(clen3:clen3) = ")"
               WRITE(lfil, "(A512)") updstr
            ELSE
               WRITE(lfil, *) "(HSPF BINOUT_ID ", (cstr(j:j), j = 1, clen1), " ", &
                     & (binnam(j:j), j = 1, clen2), ")"
            END IF

            CYCLE
            20 WRITE(99, *) "COULD NOT FIND FILE FOR BINU ", binu

         END IF
      END DO

      CLOSE(lfil)

      99999 END SUBROUTINE sync_time


   SUBROUTINE m_getstring(S)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8
      USE win32
      USE iso_c_binding

      CHARACTER(LEN=*), INTENT(OUT) :: S
      INTEGER :: l, i
      INTEGER(KIND=INT8) :: m(200)
      INTEGER(KIND=C_long) :: lr, la, lm
      CHARACTER(1) :: cnull
      INTEGER(KIND=c_int32_t) :: notused
      TYPE(overlapped_t), POINTER :: lpoverlapped
      CHARACTER(200) :: mmap

      EQUIVALENCE(m, mmap)

      cnull = c_null_char
      S = ""
      DO WHILE (len_trim(S) == 0)
         l = peeknamedpipe(HPin, cnull, notused, lr, la, lm)
         IF (l/=0 .AND. la > 0) THEN ! a message
            l = readfile(HPin, mmap, la, lr, lpoverlapped)
            !WRITE(*,*) 'm_getstring',LR,HPIN
            !WRITE(99,*) 'm_getstring',LR,HPIN
            DO i = 1, lr - 1
               S(i:i) = char(m(i))
            END DO
            !WRITE(*,*) 'm_getstring',trim(s)
         ELSE
            l = 10
            !             call sleep(%val(l))
         END IF
      END DO
      S = adjustl(S)
      S = trim(S)

   END SUBROUTINE m_getstring

END MODULE scenmod
