SUBROUTINE pspecl(Keyst, Keynd, Ndamon, Sdatim, Edatim, Spout, Stfil, Runwid, Condfg)
   USE hspf_crintp_storage, ONLY: &
         file => crinspec_file, &
         lonam => crinspec_lonam, &
         lonum => crinspec_lonum, &
         lospfl => crinspec_lospfl, &
         lospky => crinspec_lospky, &
         losplv => crinspec_losplv, &
         lospnu => crinspec_lospnu, &
         lospst => crinspec_lospst, &
         outlev => crinspec_outlev, &
         vdim => crinspec_vdim, &
         vloc => crinspec_vloc
   USE hspf_vname_state, ONLY: vnamlb, &
         optylb
   USE hspf_special_instruction_state, ONLY: spumpt
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXSPBF = 200000, MXVACC = 50

   !  + + + PURPOSE + + +
   !     Process the Special Actions block from UCI file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Stfil
   INTEGER, INTENT(INOUT) :: Runwid
   INTEGER, INTENT(INOUT) :: Condfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     NDAMON - no. of days in each month of calendar year
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     SPOUT  - runtime Special Action output level
   !     STFIL  - unit number of status file
   !     RUNWID - maximum run span width allowed by user-defined variable
   !              quantities - 0 if no restrictions
   !     CONDFG - flag indicating whether conditional special actions are
   !              used - 1 if yes, 2 if no

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SPEC + + +
   !     special action file in memory

   !  + + + SAVES + + +
   INTEGER, SAVE :: i1

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bgrp, clen, cont, errflg, i, initfg, iopt, ityp, j, locdir, messu, msgfl, n, nvacc, &
         nvnms, sclu, sgrp, spos, toptyp
   CHARACTER(15), DIMENSION(2) :: cacadd, crfadd
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   CHARACTER(6) :: dumnam
   INTEGER, DIMENSION(3) :: dumsub
   INTEGER, ALLOCATABLE, DIMENSION(:) :: spbdat, spbpos
   INTEGER, DIMENSION(LENPSP, MXSPBF) :: spbf
   REAL, DIMENSION(LENPSP, MXSPBF) :: spbfr
   INTEGER, DIMENSION(MXVACC) :: vacadd, vrfadd
   INTEGER, DIMENSION(10) :: vaccnt, vacfst

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(spbf, spbfr)
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1/1/

   !  + + + EXTERNALS + + +
   EXTERNAL hdmes2, mkaddr, pspkey, pspuci, pspumk, wmsgtt, zipi

   !     + + + HISTORY + + +
   !     12/17/2004 jlk&pbd - added call to new subroutine to handle
   !         MFACT change action

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ALLOCATE(spbdat(MXSPBF), spbpos(MXSPBF))

   messu = FIle(1)
   msgfl = FIle(15)

   sclu = 203
   bgrp = 100

   Condfg = 0

   !       echo keys
   IF (Spout >= 10) WRITE(messu, *) "KEYST,KEYND:", Keyst, Keynd

   IF (Keyst > 0) THEN
      !       special action uci instructions available
      iopt = 2
      ityp = 9
      CALL hdmes2(iopt, ityp, i1)
      IF (OUtlev > 0) THEN
         !         processing message
         WRITE(messu, 99006)

         !     + + + OUTPUT FORMATS + + +
         99006 FORMAT(/, " ", 132("="), /, " PROCESSING SPEC-ACTIONS BLOCK")
      END IF

      IF (Spout >= 10) THEN
         !         echo dates
         WRITE(messu, *) " SDATIM:", Sdatim
         WRITE(messu, *) " EDATIM:", Edatim
      END IF
      !       no special action block to process
   ELSE IF (OUtlev > 0) THEN
      !         message to that effect
      WRITE(messu, 99007)
      99007 FORMAT(/, " ", 132("="), /, " SPEC-ACTIONS BLOCK NOT FOUND")
   END IF

   IF ((Keyst >= 1) .OR. (Stfil >= 1)) THEN
      !       either a block to process or need variable library for
      !       status file

      !       read info about which operations do special actions
      i = 0
      sgrp = 51
      initfg = 1
      Loop_1_1: DO
         clen = 80
         i = i + 1
         CALL wmsgtt(msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
         READ(chstr, 99001) OPtylb(i), LOspfl(i), LOspst(i), LOspky(i), LOsplv(i), LOspnu(i), &
               LOnam(i), LOnum(i)

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(4X, a6, 7I10)
         initfg = 0
         IF (cont/=1) THEN

            !       valid variable names from msgfl
            sgrp = 52
            initfg = 1
            clen = 80
            CALL wmsgtt(msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
            READ(chstr, 99002) nvnms, locdir
            99002 FORMAT(i10, 10X, i10)
            !         echo info
            IF (Spout >= 10) WRITE(messu, *) "  NVNMS,LOCDIR:", nvnms, locdir

            !       LOCDIR specs method(s) available for spec. actions input
            !          0 - variable name required;
            !          1 - either variable name or address required;
            !          2 - address required

            IF (locdir <= 1) THEN
               !         read special actions variable name library from msgfl
               sgrp = 53
               initfg = 1
               DO n = 1, nvnms, 3
                  clen = 80
                  CALL wmsgtt(msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
                  READ(chstr, 99003)(VNamlb(i), (VDim(j, i), j = 1, 3), VLoc(i), i = n, n + 2)
                  99003 FORMAT(3(a6, 3I4, 1X, i5, 1X))
                  initfg = 0
                  IF ((cont == 0) .AND. (sgrp == 53)) THEN
                     !             go to next screen group
                     sgrp = 54
                     initfg = 1
                  END IF
               END DO
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   IF (Keyst >= 1) THEN
      !       block is present - continue processing

      !       read special-action accumulator info and library
      sgrp = 55
      initfg = 1
      nvacc = 0
      i = 0
      Loop_1_2: DO
         clen = 80
         i = i + 1
         CALL wmsgtt(msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
         READ(chstr, 99004) vacfst(i), vaccnt(i)
         99004 FORMAT(5X, 2I5)
         nvacc = nvacc + vaccnt(i)
         initfg = 0
         IF (cont/=1) THEN

            sgrp = 56
            initfg = 1
            DO n = 1, nvacc, 2
               clen = 80
               CALL wmsgtt(msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
               READ(chstr, 99005) crfadd(1), cacadd(1), crfadd(2), cacadd(2)
               99005 FORMAT(4(a15, 1X))

               !         process each address pair
               DO i = 1, 2
                  j = n + i - 1
                  IF (j <= nvacc) THEN
                     !             process this pair

                     !             get reference address
                     toptyp = 0
                     errflg = 0
                     CALL mkaddr(locdir, crfadd(i), messu, msgfl, sclu, bgrp, toptyp, errflg, &
                           dumnam, dumsub, vrfadd(j))
                     !               get accumulator address
                     IF (errflg == 0) CALL mkaddr(locdir, cacadd(i), messu, msgfl, sclu, bgrp, &
                           toptyp, errflg, dumnam, dumsub, vacadd(j))
                     IF (errflg/=0) THEN
                        !               don't use this reference
                        vrfadd(j) = 0
                        vacadd(j) = 0
                     END IF
                  END IF
               END DO
               initfg = 0
            END DO

            !       read and process lines from special actions block

            CALL pspuci(messu, msgfl, sclu, Keyst, Keynd, locdir, Sdatim, Edatim, Ndamon, MXSPBF, &
                  MXVACC, vacfst, vaccnt, vrfadd, vacadd, LENPSP, Spout, Runwid, Condfg, &
                  spos, spbf, spbfr, spbdat)

            IF (spos > 0 .OR. SPumpt > 0) THEN
               !         at least one spec act is in memory.
               !           sort special actions and generate keys
               IF (spos > 0) CALL pspkey(messu, msgfl, sclu, spos, MXSPBF, spbdat, spbf, LENPSP, &
                     Spout, spbpos)
               !           sort mult update instructions
               IF (SPumpt > 0) CALL pspumk(Sdatim, Ndamon)
               !         no entries found to process
            ELSE IF (OUtlev > 0) THEN
               !           message to this effect
               WRITE(messu, 99008)
               99008 FORMAT(/, " NO SPECIAL ACTION ENTRIES FOUND TO PROCESS")
            END IF
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

   !       echo run width
   IF (Spout >= 10) WRITE(messu, *) " runwid at end of pspecl", Runwid

   !     all done special actions
   IF (OUtlev > 0) THEN
      !       end processing message
      WRITE(messu, 99009)
      99009 FORMAT(/, " FINISHED PROCESSING SPEC-ACTIONS BLOCK", /, " ", 132("="))
   END IF

END SUBROUTINE pspecl


SUBROUTINE pspuci(Messu, Msgfl, Sclu, Keyst, Keynd, Locdir, Sdatim, Edatim, Ndamon, Mxspbf, &
      Mxvacc, Vacfst, Vaccnt, Vrfadd, Vacadd, Llnpsp, Spout, Runwid, Condfg, Spos, &
      Spbf, Spbfr, Spbdat)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinspec_ecount, &
         grptab => crinspec_grptab, &
         nopns => crinspec_nopns, &
         opntab => crinspec_opntab, &
         outlev => crinspec_outlev
   USE hspf_crintp_parameters, ONLY: maxopn
   USE hspf_vname_state, ONLY: optyl1
   USE hspf_special_user_variable_state, ONLY: spucnt, &
         spupos
   USE hspf_special_distribution_state, ONLY: mxspds, &
         spdcnt, &
         spdtst, &
         spdtcd, &
         spddfg, &
         spdfrc
   USE hspf_special_condition_state, ONLY: mxspch, &
         ncond, &
         nblock, &
         nchain, &
         chnuvq
   USE hspf_special_instruction_state, ONLY: spumpt
   USE hspf_special_quantity_state, ONLY: mxspvq, &
         nvqd, &
         uvqopx
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXBKLV = 25

   !  + + + PURPOSE + + +
   !     Read and process Special Actions lines.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN) :: Locdir
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Mxspbf
   INTEGER, INTENT(IN) :: Mxvacc
   INTEGER, INTENT(IN), DIMENSION(10) :: Vacfst
   INTEGER, INTENT(IN), DIMENSION(10) :: Vaccnt
   INTEGER, INTENT(IN), DIMENSION(Mxvacc) :: Vrfadd
   INTEGER, INTENT(IN), DIMENSION(Mxvacc) :: Vacadd
   INTEGER, INTENT(IN) :: Llnpsp
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(INOUT) :: Runwid
   INTEGER, INTENT(OUT) :: Condfg
   INTEGER, INTENT(INOUT) :: Spos
   INTEGER, INTENT(INOUT), DIMENSION(Llnpsp, Mxspbf) :: Spbf
   REAL, INTENT(OUT), DIMENSION(Llnpsp, Mxspbf) :: Spbfr
   INTEGER, INTENT(OUT), DIMENSION(Mxspbf) :: Spbdat

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     LOCDIR - specs method(s) available for spec. actions input
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     NDAMON - no. of days in each month of calendar year
   !     MXSPBF - max size of special actions buffer
   !     MXVACC - maximum number of variable accumulator references
   !     VACFST - first variable accumulator reference for each operation type
   !     VACCNT - number of variable accumulator references for each operation type
   !     VRFADD - variable accumulator reference addresses
   !     VACADD - variable accumulator addresses
   !     LLNPSP - local length of special action in buffer
   !     SPOUT  - runtime Special Action output level
   !     RUNWID - maximum run span width allowed by user-defined variable
   !              quantities - 0 if no restrictions
   !     CONDFG - flag indicating whether conditinal special actions are
   !              used - 1 if yes, 2 if no
   !     SPOS   - position in special actions instr buffer
   !     SPBF   - special action instruction buffer (integer version)
   !     SPBFR  - special action instruction buffer (real version)
   !     SPBDAT - special action instruction date

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SPEC + + +
   !     special action distributions
   !     special action file in memory
   !     user defined variable names
   !     special action conditions
   !     user defined variable quantity definitions

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: allftr, allhdr, curblk, curlvl, dcnt, delt, firsth, i, iopt, key, lrept, numhdr, &
         sgrp, stword
   INTEGER, DIMENSION(MXBKLV) :: elsefg, preblk
   CHARACTER(80) :: ucibuf

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: cknblv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0/0/

   !  + + + EXTERNALS + + +
   EXTERNAL getuci, hdmes3, omsg, pspact, pspcon, pspdis, psphdr, pspips, pspuml, pspuvn, pspuvq, &
         zipi

   !     + + + HISTORY + + +
   !     4/14/2005 jlk - added initialization for I0
   !     12/17/2004 jlk&pbd - added call to new subroutine to handle
   !         MFACT change action

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     start with no actions stored
   Spos = 0
   firsth = 0
   numhdr = 0
   allhdr = 0
   allftr = 0
   lrept = 1

   !     no conditions stored
   NCond = 0
   NChain = 0
   NBlock = 0
   CALL zipi(MXSPCH, i0, CHnuvq)

   !     initialize logical blocks
   curblk = 0
   curlvl = 0
   CALL zipi(MXBKLV, i0, preblk)
   CALL zipi(MXBKLV, i0, elsefg)

   !     no distributions stored
   dcnt = 0
   CALL zipi(MXSPDS, i0, SPdcnt)

   !     no user defined special actions
   SPucnt = 0
   !     info about first referenced variable starts at first position
   SPupos(1) = 1

   !     no user defined variable quantities
   NVqd = 0
   CALL zipi(MXSPVQ, i0, UVqopx)

   !     no update mfact instructions stored
   SPumpt = 0

   !     set run time step
   delt = GRptab(3, 1)

   !     where to start
   key = Keyst
   !     output header position
   iopt = 4
   Loop_1_1: DO

      !     begin whiledo to read lines

      !       read a uci entry
      CALL getuci(i0, key, ucibuf)
      IF (key/=Keynd) THEN
         !         this is not the last line in block
         IF (Spout >= 10) THEN
            !           echo key
            WRITE(Messu, *)
            WRITE(Messu, *) "read UCI:", key
         END IF

         IF (ucibuf(1:4) == "MULT") THEN
            !           this is an mfact update line
            CALL hdmes3(iopt, "MULT")
            CALL pspuml(ucibuf, Messu, OUtlev, Msgfl, Sclu, Spout, curblk, ECount)
         ELSE
            !           find first word in case line is a free-form conditional line
            i = 80
            stword = cknblv(i, ucibuf)
            !             set dummy stword on blank line
            IF (stword < 1) stword = 1

            IF (ucibuf(stword:stword + 2) == "@@@") THEN
               !             special action echo file header for next action line
               CALL psphdr(ucibuf, firsth, numhdr, allhdr)

            ELSE IF (ucibuf(3:8) == "UVQUAN") THEN
               !             user defined variable quantity name
               CALL hdmes3(iopt, "UVQUAN")
               CALL pspuvq(ucibuf, Messu, OUtlev, Msgfl, Sclu, Locdir, delt, MAXOPN, OPntab, &
                     NOpns, Spout, OPtyl1, ECount, Runwid)

            ELSE IF ((ucibuf(stword:stword + 2) == "IF ") .OR. (ucibuf(stword:stword + 3) == &
                     "ELSE") .OR. &
                     (ucibuf(stword:stword + 5) == "END IF")) THEN
               !             conditional
               CALL hdmes3(iopt, "CONDITIONAL")
               CALL pspcon(OUtlev, Spout, Messu, Msgfl, Sclu, MXBKLV, stword, lrept, Llnpsp, &
                     Mxspbf, Spos, Spbf, ECount, ucibuf, key, curblk, curlvl, preblk, &
                     elsefg, allftr, Runwid)
               Condfg = 1

            ELSE IF (ucibuf(3:8) == "DISTRB") THEN
               !             distribute action definition
               CALL hdmes3(iopt, "DISTRB")
               CALL pspdis(ucibuf, Messu, Msgfl, Sclu, MXSPDS, OUtlev, Spout, dcnt, SPdcnt, &
                     SPdtst, SPdtcd, SPddfg, SPdfrc, ECount)

            ELSE IF (ucibuf(3:8) == "UVNAME") THEN
               !             user defined action name
               CALL hdmes3(iopt, "UVNAME")
               CALL pspuvn(Messu, Msgfl, Sclu, OUtlev, Locdir, Spout, ECount, ucibuf, key)

            ELSE
               !             old style action
               CALL hdmes3(iopt, "CLASSIC")
               CALL pspact(ucibuf, Messu, Msgfl, Sclu, Locdir, Sdatim, Edatim, Ndamon, Mxspbf, &
                     MXSPDS, SPdcnt, delt, curblk, Vacfst, Vaccnt, Mxvacc, Vrfadd, Vacadd, &
                     Spout, LENPSP, firsth, numhdr, lrept, Spos, Spbf, Spbfr, Spbdat, &
                     Runwid)

            END IF
         END IF

      END IF
      IF (key == Keynd) THEN

         !       echo number of special actions
         IF (Spout >= 10) WRITE(Messu, *) "finished processing special action entries", Spos

         !     check to make sure logic blocks were correctly closed
         IF ((curlvl/=0) .OR. (curblk/=0)) THEN
            !       error - ifs and endifs don't match up
            sgrp = 28
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         END IF

         !       handle pipes for user-defined variable quantities
         IF (NVqd >= 1) CALL pspips(Messu, Msgfl, Sclu, Spout, Runwid)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !      write (99,*) 'numhdr,mxsphf',NUMHDR,' of',MXSPHF
   !      write (99,*) 'spos  ,mxspin',SPOS,  ' of',MXSPIN
   !      write (99,*) 'nvqd  ,mxspvq',NVQD,  ' of',MXSPVQ
   !      write (99,*) 'ncond ,mxspcn',NCOND, ' of',MXSPCN
   !      write (99,*) 'nblock,mxspbk',NBLOCK,' of',MXSPBK
   !      write (99,*) 'nchain,mxspch',NCHAIN,' of',MXSPCH
   !      IF (NBLOCK .GE. 1) THEN
   !        I= BLKPOS(NBLOCK)+ BLKCNT(NBLOCK)- 1
   !      ELSE
   !        I= 0
   !      END IF
   !      write (99,*) 'nchref,mxspcr',I,     ' of',MXSPCR
   !      write (99,*) 'spucnt,mxspuv',SPUCNT,' of',MXSPUV
   !      IF (SPUCNT .GE. 1) THEN
   !        I= SPUPOS(SPUCNT+1)
   !      ELSE
   !        I= 0
   !      END IF
   !      write (99,*) 'spuptr,mxspux',I,     ' of',MXSPUX
   !      I= 0
   !      DO 991 KEY= 1, NBLOCK
   !        IF (BLKLVL(KEY) .GT. I) THEN
   !          I= BLKLVL(KEY)
   !        END IF
   ! 991  CONTINUE
   !      write (99,*) 'deeplv,mxbklv',I,     ' of',MXBKLV

END SUBROUTINE pspuci


SUBROUTINE pspkey(Messu, Msgfl, Sclu, Spos, Mxspbf, Spbdat, Spbf, Llnpsp, Spout, Spbpos)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinspec_ecount, &
         lospfl => crinspec_lospfl, &
         lospky => crinspec_lospky, &
         losplv => crinspec_losplv, &
         lospnu => crinspec_lospnu, &
         lospst => crinspec_lospst, &
         nopns => crinspec_nopns, &
         opno => crinspec_opno, &
         opntab => crinspec_opntab
   USE hspf_crintp_parameters, ONLY: maxopn
   USE hspf_special_instruction_state, ONLY: spwsiv, &
         spins, &
         spptr
   USE hspf_scratch_cmosv, ONLY: maxosv, &
         osv
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     Sort Special Actions for each operation and set OSV keys.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Spos
   INTEGER, INTENT(IN) :: Mxspbf
   INTEGER, INTENT(INOUT), DIMENSION(Mxspbf) :: Spbdat
   INTEGER, INTENT(IN) :: Spbf
   INTEGER, INTENT(IN) :: Llnpsp
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(INOUT), DIMENSION(Mxspbf) :: Spbpos
   DIMENSION Spbf(Llnpsp, Mxspbf)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     SPOS   - position in special actions instr buffer
   !     MXSPBF - max size of special actions buffer
   !     SPBDAT - special action instruction date
   !     SPBF   - special action instruction buffer
   !     LLNPSP - local length of special action in buffer
   !     SPOUT  - runtime Special Action output level
   !     SPBPOS - special action sorted position

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SPEC + + +
   !     special action file in memory
   !     osv in scratch pad

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addr, condck, dated, fit, i, ipos, j, logblk, osvkey, osvsiz, pkey, sgrp, skey, &
         sortop, spakey, spakst, spnund, topfst, toplst, toptyp, undat, xpos
   CHARACTER(6) :: optyp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1/0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL asrti, getosv, omsg, putosv, spbkck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     no special actions saved
   spakey = 0

   IF (Spout >= 10) THEN
      !       echo header
      WRITE(Messu, *)
      WRITE(Messu, *) "------ sorting special actions -------"
   END IF
   !     sort special action instructions in place by date
   sortop = 0
   CALL asrti(sortop, Spos, Spbdat, Spbpos)

   !     process special actions through each operation in the run
   SPwsiv = 0
   DO OPno = 1, NOpns
      spnund = 0
      toptyp = OPntab(4, OPno)
      IF (Spout >= 10) THEN
         !         echo operaton info
         WRITE(Messu, *)
         WRITE(Messu, *) "*** OPNO  :", OPno, toptyp, LOspfl(toptyp)
      END IF
      IF (LOspfl(toptyp) > 0) THEN
         !         this operation is capable of handling special actions
         !         assume no special actions in this operation
         spakst = 0
         !         how big is osv for this operation
         osvkey = OPntab(7, OPno)
         osvsiz = (1 + OPntab(8, OPno) - osvkey) * 500
         !           echo osv info
         IF (Spout >= 10) WRITE(Messu, *) "    OSVKEY:", osvkey, osvsiz
         !         read in the first osv-chunk for this operation
         CALL getosv(osvkey, osvkey, MAXOSV, OSv)
         !         loop thru instructions
         DO xpos = 1, Spos
            !           see if current operation fits in the given range
            ipos = Spbpos(xpos)
            WRITE(optyp, 99001) Spbf(15, ipos), Spbf(16, ipos)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(a4, a2)
            topfst = Spbf(17, ipos)
            toplst = Spbf(18, ipos)
            fit = opnno(optyp, topfst, toplst, MAXOPN, OPntab, OPno, OPno)
            !             echo info
            IF (Spout >= 10) WRITE(Messu, *) "       FIT:", fit, topfst, toplst, xpos, ipos
            IF (fit > 0) THEN
               !             the entry does apply to this opn
               addr = Spbf(7, ipos)
               IF (addr <= osvsiz) THEN
                  !               special action within active osv space for opn
                  !               write instruction to runtime buffer
                  spakey = spakey + 1
                  IF (spakst == 0) THEN
                     !                 first instruction for this opn, set flag pointer
                     spakst = spakey
                     !                   echo first key
                     IF (Spout >= 10) WRITE(Messu, *) "  first at:", spakey
                  END IF
                  !                 echo instruction
                  IF (Spout >= 10) WRITE(Messu, *) "  instr at:", spakey, (Spbf(j, ipos), j = 1, 5)
                  DO j = 1, 14
                     SPins(j, spakey) = Spbf(j, ipos)
                  END DO
                  DO j = 15, LENSPI
                     i = j + 4
                     SPins(j, spakey) = Spbf(i, ipos)
                  END DO

                  !               set initial sort pointer to use if no undated
                  SPptr(spakey) = spakey

                  !                 this action undated
                  IF (SPins(1, spakey) == 0) spnund = spnund + 1

                  !               check condition if present
                  logblk = SPins(18, SPptr(spakey))
                  IF (logblk > 0) THEN
                     !                 check condition for proper formation
                     CALL spbkck(logblk, i1, OPno, i0, Messu, condck)
                     IF (condck == -1) THEN
                        !                   error - stack overflow
                        sgrp = 25
                        CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                     ELSE IF (condck == -2) THEN
                        !                   error - stack underflow
                        sgrp = 26
                        CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                     ELSE IF (condck == -3) THEN
                        !                   error - program bug - stack not cleared
                        sgrp = 27
                        CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                     END IF
                  END IF
                  !               not part of active osv
               ELSE IF (Spout >= 10) THEN
                  !                 echo no instruction message
                  WRITE(Messu, *) "  NO instr:", addr, osvsiz
               END IF
            END IF
         END DO

         IF (spnund > 0) THEN
            !           separate into dated and undated pools and rewrite pointers
            dated = 0
            undat = 0
            IF (Spout >= 10) WRITE(Messu, *) "opno,spakst,spakey,spnund", OPno, spakst, spakey, &
                  spnund
            DO skey = spakst, spakey
               IF (SPins(1, skey) == 0) THEN
                  !               place in undated pool
                  undat = undat + 1
                  pkey = spakey - spnund + undat
               ELSE
                  !               place in dated pool
                  dated = dated + 1
                  pkey = spakst - 1 + dated
               END IF
               SPptr(pkey) = skey
            END DO
            i = undat + dated - (spakey - spakst + 1)
            IF (Spout >= 10) THEN
               WRITE(Messu, *) "  should be zero:", i
               DO pkey = spakst, spakey
                  WRITE(Messu, *) "  pkey,spptr(pkey)", pkey, SPptr(pkey)
               END DO
            END IF
         END IF

         IF (spakst > 0) THEN
            !           space key to this instruction
            !      WRITE(99,*)'KEYS',TOPTYP,LOSPST(TOPTYP),LOSPKY(TOPTYP),
            !     $            LOSPLV(TOPTYP),LOSPNU(TOPTYP)
            ipos = LOspst(toptyp)
            OSv(ipos) = spakst
            !           final key
            ipos = LOspky(toptyp)
            OSv(ipos) = spakey
            !           special action output level
            ipos = LOsplv(toptyp)
            OSv(ipos) = Spout
            !           number of undated actions
            ipos = LOspnu(toptyp)
            OSv(ipos) = spnund
            !             echo keys
            IF (Spout >= 10) WRITE(Messu, *) "  into OSV:", spakst, spakey
         ELSE
            !           no instructions written, update osv to indicate that
            ipos = LOspst(toptyp)
            OSv(ipos) = 0
            ipos = LOspky(toptyp)
            OSv(ipos) = 0
            ipos = LOsplv(toptyp)
            OSv(ipos) = 0
            ipos = LOspnu(toptyp)
            OSv(ipos) = 0
            !             echo no actions message
            IF (Spout >= 10) WRITE(Messu, *) " ** no actions for this operation"
         END IF

         !         write osv-chunk back to disc
         CALL putosv(osvkey, osvkey, MAXOSV, OSv)
         !         special actions not allowed for this operation type
      ELSE IF (Spout >= 10) THEN
         !           echo not allowed message
         WRITE(Messu, *) "    no spec actions op type", toptyp
      END IF
      !       end operation loop
   END DO

END SUBROUTINE pspkey


SUBROUTINE pspips(Messu, Msgfl, Sclu, Spout, Runwid)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_crintp_storage, ONLY: &
         ecount => crinspec_ecount, &
         opntab => crinspec_opntab, &
         outlev => crinspec_outlev
   USE hspf_special_quantity_state, ONLY: &
         mxpipe, &
         nvqd, &
         uvqopx, &
         uvqadd, &
         uvqtyp, &
         uvqlag, &
         uvqagg, &
         uvqpos, &
         uvqlen, &
         ivqpip, &
         uvqpip, &
         uvqnam
   USE hspf_scratch_cmosv, ONLY: maxosv, &
         osv
   USE hspf_scratch_state, ONLY: &
         dppad, &
         ipad, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine lengths of pipes for user-defined variable quantities
   !     and initialize from starting OSV value of base variable

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(INOUT) :: Runwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     SPOUT  - runtime Special Action output level
   !     RUNWID - maximum run span width allowed by user-defined variable
   !              quantities - 0 if no restrictions

   !  + + + COMMON BLOCKS + + +
   !     user-defined variable quantity
   !     osv in scratch pad

   !  + + + SAVES + + +
   INTEGER, SAVE :: i6

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: dval
   INTEGER :: errflg, extra, i, keynd, keyst, lstptr, minpip, osvlen, ptr, sgrp
   CHARACTER(1), DIMENSION(6) :: obuf1
   CHARACTER(6) :: obuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daddr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i6/6/

   !  + + + EXTERNALS + + +
   EXTERNAL getosv, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   errflg = 0
   lstptr = 0
   extra = 0

   !     check run width restriction
   IF (Runwid == -1) THEN
      !       run width restriction still must be determined
      !       first try evenly dividing availiable pipe among all uvquans
      Runwid = MXPIPE / NVqd

      !       check to make sure all pipes fit
      DO i = 1, NVqd
         minpip = UVqlag(i) + UVqagg(i)
         !           must allocate extra space to this pipe
         IF (minpip > Runwid) extra = extra + minpip - Runwid
      END DO
      IF (extra > 0) THEN
         !         reduce run width to make room for extra space
         Runwid = Runwid - (extra - 1) / NVqd - 1
         IF (Runwid < 1) THEN
            !           error - too many lags and aggs for so many uvquans
            CALL omsti(MXPIPE)
            sgrp = 90
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
            errflg = 1
         END IF
      END IF
   END IF

   IF (errflg == 0) THEN
      !       calculate pointers and initialize pipe
      DO i = 1, NVqd
         UVqpos(i) = lstptr + 1
         UVqlen(i) = max(Runwid, UVqlag(i) + UVqagg(i))
         lstptr = UVqpos(i) + UVqlen(i) - 1
         IF (lstptr > MXPIPE) THEN
            !           error - pipe overflow
            CALL omsti(MXPIPE)
            sgrp = 90
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
            errflg = 1
            !           this uvquan fits in pipe
         ELSE IF (Spout >= 10) THEN
            !             echo pipe info
            WRITE(Messu, *) "  pipe first,length,last", UVqpos(i), UVqlen(i), lstptr
         END IF

         IF (errflg == 0) THEN
            !           initialize pipe to initial value in OSVM
            IF (UVqopx(i) == 0) THEN
               !             base variable is in workspace - set to zero
               DO ptr = UVqpos(i), lstptr
                  IVqpip(ptr) = 0
               END DO
            ELSE IF (UVqopx(i) == -1) THEN
               !             base variable is boolean value of a logic chain - set to undefined
               DO ptr = UVqpos(i), lstptr
                  IVqpip(ptr) = -1
               END DO
            ELSE
               !             base variable is in an osv
               keyst = OPntab(7, UVqopx(i))
               keynd = OPntab(8, UVqopx(i))
               osvlen = (keynd - keyst + 1) * 500
               IF (UVqadd(i) <= osvlen) THEN
                  !               base variable is in active osv - not necessarily
                  !               in active section!
                  CALL getosv(keyst, keynd, MAXOSV, OSv)
                  DO ptr = UVqpos(i), lstptr
                     IF (UVqtyp(i) == 2) THEN
                        !                   integer
                        IVqpip(ptr) = IPad(UVqadd(i))
                     ELSE IF (UVqtyp(i) == 3) THEN
                        !                   real
                        IF (IPad(UVqadd(i))/=-999) THEN
                           !                     valid real
                           UVqpip(ptr) = PAd(UVqadd(i))
                        ELSE
                           !                     undefined - set to zero
                           UVqpip(ptr) = 0.0
                        END IF
                     ELSE IF (UVqtyp(i) == 4) THEN
                        !                   double precision
                        IF (IPad(UVqadd(i))/=-999) THEN
                           !                     valid double precision
                           dval = DPpad(daddr(UVqadd(i)))
                           UVqpip(ptr) = sngl(dval)
                        ELSE
                           !                     undefined - set to zero
                           UVqpip(ptr) = 0.0
                        END IF
                     END IF

                  END DO
               ELSE
                  !               error - base variable address is outside of osv
                  obuff = UVqnam(i)
                  CALL omstc(i6, obuf1)
                  CALL omsti(UVqadd(i))
                  CALL omsti(osvlen)
                  sgrp = 91
                  CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                  errflg = 1
               END IF
            END IF
            IF (Spout >= 10) THEN
               !             echo entire pipe
               IF (UVqtyp(i) == 2) THEN
                  !               integer
                  WRITE(Messu, *) "  pipe", (IVqpip(ptr), ptr = UVqpos(i), lstptr)
               ELSE
                  !               real or dp
                  WRITE(Messu, *) "  pipe", (UVqpip(ptr), ptr = UVqpos(i), lstptr)
               END IF
            END IF
         END IF

         IF ((errflg == 0) .AND. (UVqopx(i) >= 0)) THEN
            !           echo pointers and pipes for all but internal boolean pipes
            IF (OUtlev > 2) THEN
               !             echo to message unit
               IF (i == 1) THEN
                  !               echo header lines
                  WRITE(Messu, 99001)

                  !     + + + OUTPUT FORMATS + + +
                  99001 FORMAT(/, " USER-DEFINED VARIABLE QUANTITIES - POINTERS AND", " PIPE", /, &
                        /, "  NAME    POS  LEN       VALUE")
               END IF
               IF (UVqtyp(i) == 2) THEN
                  !               integer
                  WRITE(Messu, 99002) UVqnam(i), UVqpos(i), UVqlen(i), IVqpip(UVqpos(i))
                  99002 FORMAT(2X, a6, 2I5, i12)
               ELSE
                  !               real or real from dp
                  WRITE(Messu, 99003) UVqnam(i), UVqpos(i), UVqlen(i), UVqpip(UVqpos(i))
                  99003 FORMAT(2X, a6, 2I5, g12.5)
               END IF
            END IF
         END IF

      END DO
   END IF

   !      write (99,*) 'lstptr,mxpipe',LSTPTR,' of',MXPIPE

END SUBROUTINE pspips


SUBROUTINE psphdr(Ucibuf, Firsth, Numhdr, Allhdr)
   USE hspf_special_instruction_state, ONLY: sphdr
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     Store new special action header and update pointers

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(OUT) :: Firsth
   INTEGER, INTENT(INOUT) :: Numhdr
   INTEGER, INTENT(INOUT) :: Allhdr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIBUF - buffer containing current record from uci file
   !     FIRSTH - index of first header for upcoming action line
   !     NUMHDR - number of header lines for upcoming action line
   !     ALLHDR - total number of header lines read so far

   !  + + + COMMON BLOCKS + + +
   !     special action file in memory

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Allhdr < MXSPHF) THEN
      !       room to store header
      Allhdr = Allhdr + 1
      !         this is first header
      IF (Numhdr == 0) Firsth = Allhdr
      Numhdr = Numhdr + 1
      SPhdr(Allhdr) = Ucibuf
   END IF

END SUBROUTINE psphdr


SUBROUTINE pspftr(Ucibuf, Spos, Llnpsp, Mxspbf, Lrept, Spbf, Allftr)
   USE hspf_special_instruction_state, ONLY: spftr
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     Store new special action footer and update pointers

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Spos
   INTEGER, INTENT(IN) :: Llnpsp
   INTEGER, INTENT(IN) :: Mxspbf
   INTEGER, INTENT(IN) :: Lrept
   INTEGER, INTENT(INOUT), DIMENSION(Llnpsp, Mxspbf) :: Spbf
   INTEGER, INTENT(INOUT) :: Allftr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIBUF - buffer containing current record from uci file
   !     SPOS   - position in special actions instr buffer
   !     LLNPSP - local length of special action in buffer
   !     MXSPBF - max size of special actions buffer
   !     LREPT  - number of times last action was repeated
   !     SPBF   - special action instruction buffer
   !     ALLFTR - total number of footer lines read so far

   !  + + + COMMON BLOCKS + + +
   !     special action file in memory

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: pos

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Allftr < MXSPHF) THEN
      !       room to store footer
      Allftr = Allftr + 1
      SPftr(Allftr) = Ucibuf(1:20)

      !       update pointers for all applicable actions
      DO pos = Spos - Lrept + 1, Spos
         !           this is first footer
         IF (Spbf(30, pos) == 0) Spbf(29, pos) = Allftr
         Spbf(30, pos) = Spbf(30, pos) + 1
      END DO
   END IF

END SUBROUTINE pspftr


SUBROUTINE pspuvq(Ucibuf, Messu, Outlev, Msgfl, Sclu, Locdir, Delt, Maxopn, Opntab, Nopns, Spout, &
      Optyl1, Ecount, Runwid)
   USE hspf_special_quantity_state, ONLY: &
         mxspvq, &
         nvqd, &
         uvqopn, &
         uvqopx, &
         uvqsub, &
         uvqadd, &
         uvqtyp, &
         uvqlag, &
         uvqagg, &
         uvqafg, &
         uvqmul, &
         uvqnam, &
         uvqbnm, &
         uvqnm1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     read and process user-defined variable quantity from ucifl

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Locdir
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(IN) :: Nopns
   INTEGER, INTENT(IN) :: Spout
   CHARACTER(1), INTENT(IN), DIMENSION(60) :: Optyl1
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Runwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIBUF - buffer containing current record from uci file
   !     MESSU  - unit number to write messages on
   !     OUTLEV - output level
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     LOCDIR - specs method(s) available for spec. actions input
   !              0 - variable name required;
   !              1 - either variable name or address required;
   !              2 - address required
   !     DELT   - simulation interval in minutes
   !     MAXOPN - maximum number of operations
   !     OPNTAB - information on operations
   !     NOPNS  - number of operations
   !     SPOUT  - runtime Special Action output level
   !     OPTYL1 - operation type name library
   !     ECOUNT - error count
   !     RUNWID - maximum run span width allowed by user-defined variable
   !              quantities - 0 if no restrictions

   !  + + + COMMON BLOCKS + + +
   !     user defined variable quantity definitions

   !  + + + SAVES + + +
   INTEGER, SAVE :: i1, i2, i4, i6, i60, i80
   INTEGER, DIMENSION(4), SAVE :: tcmin

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bgrp, errflg, i, imax, imin, j, sdelt, sgrp, tcode, topx
   CHARACTER(15) :: caddr
   CHARACTER(1), DIMENSION(6) :: copty1, obuf1
   CHARACTER(6) :: coptyp, obuff
   CHARACTER(2), DIMENSION(2) :: ctcode
   CHARACTER(4) :: ctran
   CHARACTER(1), DIMENSION(80) :: ebuf1
   CHARACTER(80) :: ebuff
   INTEGER, DIMENSION(2) :: tstep

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(coptyp, copty1(1)), (obuff, obuf1(1)), (ebuff, ebuf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, i2, i4, i6, i60, i80/1, 2, 4, 6, 60, 80/
   DATA tcmin/0, 1, 60, 1440/

   !  + + + EXTERNALS + + +
   EXTERNAL cktcod, mkaddr, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   errflg = 0
   bgrp = 102

   NVqd = NVqd + 1
   IF (NVqd > MXSPVQ) THEN
      !       error - too many uvquans
      errflg = 1
      CALL omsti(MXSPVQ)
      sgrp = 77
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

   IF (errflg == 0) THEN
      !       read line
      READ(Ucibuf, 99001, ERR=50) UVqnam(NVqd), coptyp, UVqopn(2, NVqd), caddr, UVqtyp(NVqd), &
            UVqmul(NVqd), ctcode(1), tstep(1), ctcode(2), tstep(2), ctran

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(9X, a6, 1X, a6, 1X, i3, 1X, a15, i3, f10.0, 2(1X, a2, i3), 1X, a4)
      GOTO 100
      !         error - read format
      50 ebuff = Ucibuf
      CALL omstc(i80, ebuf1)
      sgrp = 60
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      errflg = 1
      100 IF (Spout >= 10) THEN
         !         echo initial read
         WRITE(Messu, 99002) UVqnam(NVqd), coptyp, UVqopn(2, NVqd), caddr, UVqtyp(NVqd), &
               UVqmul(NVqd), ctcode(1), tstep(1), ctcode(2), tstep(2), ctran

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT("  UVQUAN :", a6, ": COPTYP :", a6, ": OPTNO ", i3, " CADDR :", a15, &
               ": UVQTYP", i2, " UVQMUL ", g10.4, " LAGCOD :", a2, ": LAGSTP ", i3, /, &
               "  AGGCOD :", a2, ": AGGSTP ", i3, " TRNCOD :", a4, ":")
      END IF
   END IF

   IF ((errflg == 0) .AND. (NVqd > 1)) THEN
      !       check name for uniqueness
      i = NVqd - 1
      obuff(1:6) = UVqnam(NVqd)
      j = chkstr(i6, i, obuf1, UVqnm1)
      IF (j/=0) THEN
         !         error - repeated name
         errflg = 1
         obuff(1:6) = UVqnam(NVqd)
         CALL omstc(i6, obuf1)
         sgrp = 61
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      END IF
   END IF

   IF (errflg == 0) THEN
      !       check operation type and store in integer version

      IF (coptyp == "GLOBAL") THEN
         !         special case for global workspace variable
         UVqopn(1, NVqd) = 0
         UVqopn(2, NVqd) = 0
      ELSE
         !         check for legal operation type
         UVqopn(1, NVqd) = chkstr(i6, i60, copty1, Optyl1)
         IF (UVqopn(1, NVqd) <= 0) THEN
            !           error - invalid operation type
            obuff(1:6) = UVqnam(NVqd)
            CALL omstc(i6, obuf1)
            CALL omstc(i6, copty1)
            sgrp = 62
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            errflg = 1
         END IF
      END IF
      !         echo operation type
      IF (Spout >= 10) WRITE(Messu, *) "  operation type", UVqopn(1, NVqd)
   END IF

   IF (errflg == 0) THEN
      !       check opid and find its row in operation table
      IF (UVqopn(1, NVqd) == 0) THEN
         !         workspace - no operation
         UVqopx(NVqd) = 0
      ELSE
         !         see if base operation is active
         topx = opnno(coptyp, UVqopn(2, NVqd), UVqopn(2, NVqd), Maxopn, Opntab, i1, Nopns)
         IF (topx <= 0) THEN
            !           error - base variable not available
            obuff(1:6) = UVqnam(NVqd)
            CALL omstc(i6, obuf1)
            CALL omstc(i6, copty1)
            CALL omsti(UVqopn(2, NVqd))
            sgrp = 63
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            errflg = 1
            UVqopx(NVqd) = 0
         ELSE
            !           store row number
            UVqopx(NVqd) = topx
         END IF
      END IF
      !         echo operation index
      IF (Spout >= 10) WRITE(Messu, *) "  operation index", UVqopx(NVqd)
   END IF

   IF (errflg == 0) THEN
      !       get address of base variable
      CALL mkaddr(Locdir, caddr, Messu, Msgfl, Sclu, bgrp, UVqopn(1, NVqd), errflg, UVqbnm(NVqd), &
            UVqsub(1, NVqd), UVqadd(NVqd))
      IF (Spout >= 10) THEN
         !         echo base variable info
         WRITE(Messu, 99003) UVqbnm(NVqd), (UVqsub(i, NVqd), i = 1, 3), UVqadd(NVqd)
         99003 FORMAT("  UVQBNM,UVQSUB,ADDR: ", a6, 3I3, i6)
      END IF
   END IF

   IF (errflg == 0) THEN
      !       check type code
      !         default to real
      IF (UVqtyp(NVqd) == 0) UVqtyp(NVqd) = 3
      imin = 2
      imax = 4
      IF ((UVqtyp(NVqd) < imin) .OR. (UVqtyp(NVqd) > imax)) THEN
         !         error - bad type code
         obuff(1:6) = UVqnam(NVqd)
         CALL omstc(i6, obuf1)
         CALL omsti(UVqtyp(NVqd))
         CALL omsti(imin)
         CALL omsti(imax)
         sgrp = 64
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         errflg = 1
         UVqtyp(NVqd) = 3
      END IF
      !         echo type
      IF (Spout >= 10) WRITE(Messu, *) "  type", UVqtyp(NVqd)
   END IF

   IF (errflg == 0) THEN
      !       check multiplier
      !         default to one
      IF (UVqmul(NVqd) == 0.0) UVqmul(NVqd) = 1.0
      !         echo multiplier
      IF (Spout >= 10) WRITE(Messu, *) "  multiplier", UVqmul(NVqd)
   END IF

   IF (errflg == 0) THEN
      !       check lag and aggregate intervals

      DO i = 1, 2
         !         check tcode
         CALL cktcod(ctcode(i), Messu, Msgfl, Sclu, Ecount, errflg, tcode)
         IF (tcode > 4) THEN
            !           error - tcode cannot be months or years
            obuff(1:6) = UVqnam(NVqd)
            CALL omstc(i6, obuf1)
            CALL omstc(i2, ctcode(i))
            sgrp = 65
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            errflg = 1
            tcode = 4
            !           check tstep
         ELSE IF (tstep(i) < 0) THEN
            !             tstep out of range
            obuff(1:6) = UVqnam(NVqd)
            CALL omstc(i6, obuf1)
            CALL omsti(tstep(i))
            sgrp = 66
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            errflg = 1
            tstep(i) = 1
         ELSE
            !             calculate intervals
            sdelt = tstep(i) * (tcmin(tcode) / Delt)
            IF (i == 1) THEN
               !               lag defaults to zero
               UVqlag(NVqd) = sdelt
               !                 echo lag interval
               IF (Spout >= 10) WRITE(Messu, *) "  lag intervals", UVqlag(NVqd)
            ELSE IF (i == 2) THEN
               !               aggregation defaults to one
               UVqagg(NVqd) = max(sdelt, i1)
               !                 echo aggregate interval
               IF (Spout >= 10) WRITE(Messu, *) "  ag intervals", UVqagg(NVqd)
            END IF
         END IF
      END DO
   END IF

   IF (errflg == 0) THEN
      !       check aggregation transormation function
      IF ((ctran == "SUM ") .OR. (ctran == "    ")) THEN
         !         sum over intervals - default
         UVqafg(NVqd) = 1
      ELSE IF ((ctran == "AVER") .AND. (UVqtyp(NVqd) >= 3)) THEN
         !         average over intervals - real or dp only
         UVqafg(NVqd) = 2
      ELSE IF (ctran == "MAX ") THEN
         !         maximum over intervals
         UVqafg(NVqd) = 3
      ELSE IF (ctran == "MIN ") THEN
         !         minimum over intervals
         UVqafg(NVqd) = 4
      ELSE
         !         error - invalid aggregation code
         CALL omstc(i4, ctran)
         obuff(1:6) = UVqnam(NVqd)
         CALL omstc(i6, obuf1)
         sgrp = 67
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         errflg = 1
      END IF
      !         echo aggregation function code
      IF (Spout >= 10) WRITE(Messu, *) "  aggregation code", UVqafg(NVqd)
   END IF

   IF (errflg == 0) THEN
      !       condition was legal

      !         run width must be determined in pspips
      IF (Runwid == 0) Runwid = -1

      !       echo definition
      IF (Outlev > 2) THEN
         !         echo to message unit
         IF (NVqd == 1) THEN
            !           echo header lines
            WRITE(Messu, 99004)
            99004 FORMAT(/, " USER-DEFINED VARIABLE QUANTITIES", /, /, "  NAME OPTYP", &
                  " OPTNO OPNO      ADDR TYP  MULTIPLY LAGIVL AGGIVL ", "AGGCD")
         END IF
         WRITE(Messu, 99005) UVqnam(NVqd), UVqopn(1, NVqd), UVqopn(2, NVqd), UVqopx(NVqd), &
               UVqadd(NVqd), UVqtyp(NVqd), UVqmul(NVqd), UVqlag(NVqd), UVqagg(NVqd), &
               UVqafg(NVqd)
         99005 FORMAT(a6, 2I6, i5, i10, i4, g10.3, 2I7, i6)
      END IF
   ELSE
      !       ignore condition
      NVqd = NVqd - 1
   END IF

END SUBROUTINE pspuvq


SUBROUTINE pspcon(Outlev, Spout, Messu, Msgfl, Sclu, Mxbklv, Stword, Lrept, Llnpsp, Mxspbf, Spos, &
      Spbf, Ecount, Ucibuf, Key, Curblk, Curlvl, Preblk, Elsefg, Allftr, Runwid)
   USE hspf_special_condition_state, ONLY: &
         mxspbk, &
         mxspch, &
         mxspcr, &
         nblock, &
         blkcnt, &
         blkpos, &
         blkchn, &
         blklvl, &
         nchain, &
         chncnd, &
         chnuvq, &
         chnkey
   USE hspf_special_quantity_state, ONLY: &
         mxspvq, &
         nvqd, &
         uvqopn, &
         uvqopx, &
         uvqsub, &
         uvqadd, &
         uvqtyp, &
         uvqlag, &
         uvqagg, &
         uvqafg, &
         uvqmul, &
         uvqnam, &
         uvqbnm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     Read and process special action condition from ucifl.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Mxbklv
   INTEGER, INTENT(IN) :: Stword
   INTEGER, INTENT(IN) :: Lrept
   INTEGER, INTENT(IN) :: Llnpsp
   INTEGER, INTENT(IN) :: Mxspbf
   INTEGER, INTENT(IN) :: Spos
   INTEGER, INTENT(INOUT), DIMENSION(Llnpsp, Mxspbf) :: Spbf
   INTEGER, INTENT(INOUT) :: Ecount
   CHARACTER(80), INTENT(INOUT) :: Ucibuf
   INTEGER, INTENT(INOUT) :: Key
   INTEGER, INTENT(INOUT) :: Curblk
   INTEGER, INTENT(INOUT) :: Curlvl
   INTEGER, INTENT(INOUT), DIMENSION(Mxbklv) :: Preblk
   INTEGER, INTENT(INOUT), DIMENSION(Mxbklv) :: Elsefg
   INTEGER, INTENT(INOUT) :: Allftr
   INTEGER, INTENT(INOUT) :: Runwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - output level
   !     SPOUT  - runtime Special Action output level
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     MXBKLV - maximum number of nesting levels for logic blocks
   !     STWORD - position of keyword (IF, ELSE, or END IF) in text buffer
   !     LLNPSP - local length of special action in buffer
   !     MXSPBF - max size of special actions buffer
   !     SPOS   - position in special actions instr buffer
   !     SPBF   - special action instruction buffer
   !     ECOUNT - error count
   !     UCIBUF - buffer containing current record from uci file
   !     KEY    - next record number in uci file
   !     CURBLK - current logic block
   !     CURLVL - current nesting level
   !     PREBLK - logic block for previous nesting level(s)
   !     ELSEFG - flag indicating whether an ELSE (not ELSE IF) has occurred
   !              in each nesting level
   !     ALLFTR - total number of footer lines read so far
   !     RUNWID - maximum run span width allowed by user-defined variable
   !              quantities - 0 if no restrictions

   !  + + + COMMON BLOCKS + + +
   !     special action file in memory
   !     special action conditions
   !     user defined variable quantity definitions

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chnflg, i, j, keyst, lstref, newchn, numlin, precnt, prepos, sgrp, stline

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, pspftr, sparse

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   chnflg = 0
   keyst = Key

   IF (Ucibuf(Stword:Stword + 2) == "IF ") THEN
      !       new block and nesting level

      IF (Curlvl >= Mxbklv) THEN
         !         error - nesting too deep
         CALL omsti(Key)
         CALL omsti(Mxbklv)
         sgrp = 70
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE IF (NBlock >= MXSPBK) THEN
         !         error - too many logic blocks
         CALL omsti(Key)
         CALL omsti(MXSPBK)
         sgrp = 74
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE
         !         process block

         !         increase nesting level and store block for previous level
         Curlvl = Curlvl + 1
         Preblk(Curlvl) = Curblk
         Elsefg(Curlvl) = 0

         IF (Outlev > 2) THEN
            !           echo beginning of IF block
            WRITE(Messu, 99001) Curlvl

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(/, "  IF: NESTING LEVEL", i3)
         END IF

         !         current logic block is new logic block
         NBlock = NBlock + 1

         !         define chains for new block

         IF (Curlvl == 1) THEN
            !           no previous level to copy chains from
            IF (NBlock <= 1) THEN
               !             no previous blocks
               BLkpos(NBlock) = 1
            ELSE
               !             position pointer after last block
               BLkpos(NBlock) = BLkpos(NBlock - 1) + BLkcnt(NBlock - 1)
            END IF
            BLkcnt(NBlock) = 1
            precnt = 0
         ELSE
            !           copy chain references from previous level

            !           set pointers

            !           position and count for previous level
            prepos = BLkpos(Preblk(Curlvl))
            precnt = BLkcnt(Preblk(Curlvl))

            !           current position depends on previous block, not level
            BLkpos(NBlock) = BLkpos(NBlock - 1) + BLkcnt(NBlock - 1)
            !           current count is that for previous level plus one for new chain
            BLkcnt(NBlock) = precnt + 1

            !           copy chain references
            j = BLkpos(NBlock)
            DO i = prepos, prepos + precnt - 1
               BLkchn(j) = BLkchn(i)
               j = j + 1
            END DO
         END IF

         !         add new chain
         stline = Stword + 3
         CALL sparse(Spout, stline, Outlev, Messu, Msgfl, Sclu, Ecount, Ucibuf, Key, newchn, &
               numlin)
         IF (newchn > 0) THEN
            !           condition processed properly
            NChain = NChain + 1
            lstref = BLkpos(NBlock) + precnt
            IF (NChain > MXSPCH) THEN
               !             error - too many chains
               newchn = 0
               CALL omsti(Key)
               CALL omsti(MXSPCH)
               sgrp = 75
               CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            ELSE IF (lstref > MXSPCR) THEN
               !             error - too many chain references
               newchn = 0
               CALL omsti(Key)
               CALL omsti(MXSPCR)
               sgrp = 76
               CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            ELSE
               !             store new chain
               CHncnd(NChain) = newchn
               BLkchn(lstref) = NChain
               chnflg = NChain
               CHnkey(NChain) = keyst
            END IF
         END IF
         IF (newchn <= 0) THEN
            !           error occurred in condition - reset block pointers
            BLkcnt(NBlock) = 0
            BLkpos(NBlock) = 0
            NBlock = NBlock - 1
            Preblk(Curlvl) = 0
            Curlvl = Curlvl - 1
         ELSE
            !           this block ok
            Curblk = NBlock
            BLklvl(Curblk) = Curlvl
         END IF
      END IF

   ELSE IF (Ucibuf(Stword:Stword + 3) == "ELSE") THEN
      !       new block

      IF (Curlvl < 1) THEN
         !         error - else without matching if
         CALL omsti(Key)
         sgrp = 71
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE IF (Elsefg(Curlvl) == 1) THEN
         !         error - an ELSE (not ELSE IF) has already occurred at this level
         CALL omsti(Key)
         sgrp = 73
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE IF (NBlock >= MXSPBK) THEN
         !         error - too many logic blocks
         CALL omsti(Key)
         CALL omsti(MXSPBK)
         sgrp = 74
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE
         !         process block

         !         set pointers
         prepos = BLkpos(Curblk)
         precnt = BLkcnt(Curblk)
         NBlock = NBlock + 1
         BLkpos(NBlock) = BLkpos(NBlock - 1) + BLkcnt(NBlock - 1)
         BLkcnt(NBlock) = precnt
         lstref = BLkpos(NBlock) + BLkcnt(NBlock) - 1

         !         copy chain references
         j = BLkpos(NBlock)
         DO i = prepos, prepos + precnt - 1
            BLkchn(j) = BLkchn(i)
            j = j + 1
         END DO

         !         negate last chain reference to require that it is false
         BLkchn(lstref) = -BLkchn(lstref)

         IF (Ucibuf(Stword:Stword + 7) == "ELSE IF ") THEN
            !           add new chain

            IF (Outlev > 2) THEN
               !             echo beginning of ELSE IF block
               WRITE(Messu, 99002)
               99002 FORMAT("  ELSE IF")
            END IF

            !           update pointers
            BLkcnt(NBlock) = BLkcnt(NBlock) + 1
            lstref = lstref + 1
            !           parse rest of line
            stline = Stword + 8
            CALL sparse(Spout, stline, Outlev, Messu, Msgfl, Sclu, Ecount, Ucibuf, Key, newchn, &
                  numlin)
            IF (newchn > 0) THEN
               !             condition processed properly
               NChain = NChain + 1
               IF (NChain > MXSPCH) THEN
                  !               error - too many chains
                  newchn = 0
                  CALL omsti(Key)
                  CALL omsti(MXSPCH)
                  sgrp = 75
                  CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
               ELSE IF (lstref > MXSPCR) THEN
                  !               error - too many chain references
                  newchn = 0
                  CALL omsti(Key)
                  CALL omsti(MXSPCR)
                  sgrp = 76
                  CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
               ELSE
                  !               store new chain
                  CHncnd(NChain) = newchn
                  BLkchn(lstref) = NChain
                  chnflg = NChain
                  CHnkey(NChain) = keyst
               END IF
            END IF
            IF (newchn <= 0) THEN
               !             error occurred in condition - reset block pointers
               BLkcnt(NBlock) = 0
               BLkpos(NBlock) = 0
               NBlock = NBlock - 1
            ELSE
               !             this block ok
               Curblk = NBlock
            END IF
         ELSE
            !           plain else is last possible block at this level
            Elsefg(Curlvl) = 1
            Curblk = NBlock

            IF (Outlev > 2) THEN
               !             echo beginning of ELSE IF block
               WRITE(Messu, 99003)
               99003 FORMAT("  ELSE")
            END IF

            !           store footer
            CALL pspftr(Ucibuf, Spos, Llnpsp, Mxspbf, Lrept, Spbf, Allftr)
         END IF
         BLklvl(Curblk) = Curlvl
      END IF
   ELSE IF (Ucibuf(Stword:Stword + 5) == "END IF") THEN
      !       end of nesting level
      IF (Curlvl < 1) THEN
         !         error - endif without matching if
         CALL omsti(Key)
         sgrp = 72
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE
         !         update pointers
         Curblk = Preblk(Curlvl)
         Preblk(Curlvl) = 0
         Elsefg(Curlvl) = 0

         IF (Outlev > 2) THEN
            !           echo end of IF block
            WRITE(Messu, 99004) Curlvl
            99004 FORMAT("  END IF: NESTING LEVEL", i3, /)
         END IF
         Curlvl = Curlvl - 1

         !         store footer
         CALL pspftr(Ucibuf, Spos, Llnpsp, Mxspbf, Lrept, Spbf, Allftr)
      END IF
   ELSE
      !       program bug
      WRITE(*, *) "BUG ON CONDITION KEYWORDS ON LINE", Key
      WRITE(*, *) Ucibuf
      STOP
   END IF

   IF (chnflg > 0) THEN
      !       need an internal uvquan for boolean value
      NVqd = NVqd + 1
      IF (NVqd > MXSPVQ) THEN
         !         error - too many uvquans
         CALL omsti(MXSPVQ)
         sgrp = 77
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE
         !         construct uvquan
         CHnuvq(NChain) = NVqd
         UVqopn(1, NVqd) = -1
         UVqopn(2, NVqd) = -1
         UVqopx(NVqd) = -1
         UVqnam(NVqd) = "INTRNL"
         UVqbnm(NVqd) = "INTRNL"
         UVqsub(1, NVqd) = 0
         UVqsub(2, NVqd) = 0
         UVqsub(3, NVqd) = 0
         UVqtyp(NVqd) = 2
         UVqadd(NVqd) = -NChain
         UVqmul(NVqd) = 1.0
         UVqlag(NVqd) = 0
         UVqagg(NVqd) = 1
         UVqafg(NVqd) = 1

         !           run width must be determined in pspips
         IF (Runwid == 0) Runwid = -1
      END IF
   END IF

END SUBROUTINE pspcon


SUBROUTINE pspdis(Ucibuf, Messu, Msgfl, Sclu, Mxspds, Outlev, Spout, Dcnt, Spdcnt, Spdtst, Spdtcd, &
      Spddfg, Spdfrc, Ecount)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     read and process special action distribution from ucifl

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Mxspds
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(INOUT) :: Dcnt
   INTEGER, INTENT(INOUT), DIMENSION(Mxspds) :: Spdcnt
   INTEGER, INTENT(INOUT), DIMENSION(Mxspds) :: Spdtst
   INTEGER, INTENT(INOUT), DIMENSION(Mxspds) :: Spdtcd
   INTEGER, INTENT(INOUT), DIMENSION(Mxspds) :: Spddfg
   REAL, INTENT(INOUT), DIMENSION(10, Mxspds) :: Spdfrc
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIBUF - buffer containing current record from uci file
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     MXSPDS - maximum number of distributions
   !     OUTLEV - output level
   !     SPOUT  - runtime Special Action output level
   !     DCNT   - number of distributions processed so far
   !     SPDCNT - count of fractions for this distribution
   !     SPDTST - timestep between fractions for this distribution
   !     SPDTCD - time code for this distribution
   !     SPDDFG - deferral code for this distribution 1 - skip
   !                                                  2 - shift
   !                                                  3 - accum
   !     SPDFRC - fraction of action at each timestep of distribution
   !     ECOUNT - error count

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i1

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(5) :: cdeff1
   CHARACTER(5) :: cdeffg
   INTEGER :: cnt, deffg, errflg, i, imax, ind, sgrp, tcode, tstep
   CHARACTER(2) :: ctcode
   CHARACTER(1), DIMENSION(80) :: cubuf1
   REAL, DIMENSION(10) :: fract

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(cdeffg, cdeff1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1/1/

   !  + + + EXTERNALS + + +
   EXTERNAL cktcod, cvarar, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tcode = 0
   deffg = 0
   errflg = 0

   READ(Ucibuf, 99001, ERR=100) ind, cnt, ctcode, tstep, cdeffg, fract

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(8X, i3, 1X, i3, 1X, a2, 1X, i3, 1X, a5, 2X, 10F5.2)
   !       echo initial read
   IF (Spout >= 10) WRITE(Messu, *) "  DISTRB:", ind, cnt, ctcode, tstep, cdeffg, &
         (fract(i), i = 1, cnt)

   IF ((ind < i1) .OR. (ind > Mxspds)) THEN
      !       error - distribution index number out of range
      CALL omsti(ind)
      CALL omsti(i1)
      CALL omsti(Mxspds)
      sgrp = 30
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      errflg = 1
   ELSE
      !       index in range
      IF (Spdcnt(ind)/=0) THEN
         !         error - this distribution index already in use
         CALL omsti(ind)
         sgrp = 31
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         errflg = 1
         ind = 0
      END IF
      !         echo index
      IF (Spout >= 10) WRITE(Messu, *) "  index", ind

      !       check time code
      CALL cktcod(ctcode, Messu, Msgfl, Sclu, Ecount, errflg, tcode)
      !         echo tcode
      IF (Spout >= 10) WRITE(Messu, *) "  tcode", tcode

      !       check deferral code
      IF (cdeffg == " SKIP" .OR. cdeffg == "     ") THEN
         !         this is the default
         deffg = 1
      ELSE IF (cdeffg == "SHIFT") THEN
         deffg = 2
      ELSE IF (cdeffg == "ACCUM") THEN
         deffg = 3
      ELSE
         !         unknown deferral flag
         i = 5
         CALL omstc(i, cdeff1)
         sgrp = 32
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         errflg = 1
      END IF
      !         echo deferral code
      IF (Spout >= 10) WRITE(Messu, *) "  deferral code", deffg

      IF (tstep < i1) THEN
         !         bad timestep
         CALL omsti(tstep)
         sgrp = 33
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         errflg = 1
         tstep = 1
      END IF
      !         echo time step
      IF (Spout >= 10) WRITE(Messu, *) "  time step", tstep

      imax = 10
      IF ((cnt < i1) .OR. (cnt > imax)) THEN
         !         bad fraction count
         CALL omsti(cnt)
         CALL omsti(i1)
         CALL omsti(imax)
         sgrp = 34
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         errflg = 1
         cnt = 0
      END IF
      !         echo count
      IF (Spout >= 10) WRITE(Messu, *) "  count", cnt

      IF (errflg == 0) THEN
         !         fill in info for this distribution
         Spdcnt(ind) = cnt
         Spdtst(ind) = tstep
         Spdtcd(ind) = tcode
         Spddfg(ind) = deffg
         DO i = 1, 10
            IF (i <= cnt) THEN
               Spdfrc(i, ind) = fract(i)
            ELSE
               Spdfrc(i, ind) = 0.0
            END IF
         END DO
      END IF
   END IF

   GOTO 200
   !       read error
   100 i = 80
   CALL cvarar(i, Ucibuf, i, cubuf1)
   CALL omstc(i, cubuf1)
   sgrp = 35
   CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   errflg = 1

   200 IF (Outlev > 2) THEN
      !       echo distribution
      Dcnt = Dcnt + 1
      IF (Dcnt == 1) THEN
         !         distribution echo header
         WRITE(Messu, 99002)

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT(/, " DISTRIBUTIONS", /, "   INDEX TSTEP CTCODE TCODE CDEFFG DEFFG  CNT", &
               " FRACTIONS")
      END IF
      !       output all parms of distribution
      WRITE(Messu, 99003) ind, Spdtst(ind), ctcode, Spdtcd(ind), cdeffg, Spddfg(ind), &
            Spdcnt(ind), (Spdfrc(i, ind), i = 1, cnt)
      99003 FORMAT(3X, i5, i6, 5X, a2, i6, 2X, a5, i6, i5, 1X, 10F8.5)
   END IF

END SUBROUTINE pspdis


SUBROUTINE pspuvn(Messu, Msgfl, Sclu, Outlev, Locdir, Spout, Ecount, Ucibuf, Key)
   USE hspf_special_user_variable_state, ONLY: &
         mxspuv, &
         mxspux, &
         spucnt, &
         spupos, &
         sputyp, &
         spusub, &
         spuadd, &
         spuact, &
         spufrc, &
         spuvnm, &
         spunam
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     read and process a user defined special action

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Locdir
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(INOUT) :: Ecount
   CHARACTER(80), INTENT(INOUT) :: Ucibuf
   INTEGER, INTENT(INOUT) :: Key

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number of file containg message text
   !     SCLU   - cluster in file containing error text
   !     OUTLEV - output level
   !     LOCDIR - specs method(s) available for spec. actions input
   !              0 - variable name required;
   !              1 - either variable name or address required;
   !              2 - address required
   !     SPOUT  - runtime Special Action output level
   !     ECOUNT - error count
   !     UCIBUF - buffer containing current record from uci file

   !  + + + COMMON BLOCKS + + +
   !     user defined special actions

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i3, i6, i80

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bgrp, count, errflg, i, indent, j, loptyp, sgrp, upos
   CHARACTER(30) :: btmp
   CHARACTER(1), DIMENSION(30) :: btmp1
   CHARACTER(1), DIMENSION(6) :: echbu1
   CHARACTER(6) :: echbuf
   CHARACTER(1) :: space
   CHARACTER(80) :: tbuff
   CHARACTER(1), DIMENSION(80) :: tbuff1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(echbuf, echbu1), (btmp, btmp1), (tbuff, tbuff1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i3, i6, i80/0, 3, 6, 80/

   !  + + + EXTERNALS + + +
   EXTERNAL chrins, getind, getuci, mkaddr, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   errflg = 0
   bgrp = 104
   space = " "

   !     don't know what type of operation
   loptyp = 0

   !     how many variables associated with user defined special action
   READ(Ucibuf, 99001, ERR=100) count

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(16X, i3)
   GOTO 200
   !       error - cannot read count
   100 echbuf(1:6) = Ucibuf(11:16)
   CALL omstc(i6, echbu1)
   echbuf(1:3) = Ucibuf(17:19)
   i = 3
   CALL omstc(i, echbu1)
   sgrp = 43
   CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   !       echo initial read
   200 IF (Spout >= 10) WRITE(Messu, *) "  UVNAME: ", Ucibuf(11:16), " count is", count

   IF (SPucnt >= MXSPUV - 1) THEN
      !       error - too many user defined special actions
      i = MXSPUV - 1
      CALL omsti(i)
      sgrp = 40
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      errflg = 1
      !       position ucifl at right spot
      IF (count > 2) THEN
         Loop_1_1: DO
            !           need to skip records in uci file
            CALL getuci(i0, Key, Ucibuf)
            count = count - 2
            IF (count <= 2) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

   IF (errflg == 0) THEN
      !       save this user defined special action, location
      SPucnt = SPucnt + 1

      !       user defined name
      READ(Ucibuf(11:16), 99002) SPuvnm(SPucnt)
      99002 FORMAT(a6)
      !       position where next will start
      SPupos(SPucnt + 1) = SPupos(SPucnt) + count
      IF (SPupos(SPucnt + 1) > MXSPUX) THEN
         !         error - too many total variables
         echbuf = SPuvnm(SPucnt)
         CALL omstc(i6, echbu1)
         CALL omsti(MXSPUX)
         sgrp = 41
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         errflg = 1
      END IF
   END IF

   IF (errflg == 0) THEN
      !       process references to variables
      upos = SPupos(SPucnt)

      DO i = 1, count
         IF (mod(i, 2) == 0) THEN
            btmp = Ucibuf(51:80)
         ELSE
            btmp = Ucibuf(21:50)
         END IF
         !         need to determine address of referenced name
         CALL mkaddr(Locdir, btmp(1:15), Messu, Msgfl, Sclu, bgrp, loptyp, errflg, SPunam(upos), &
               SPusub(1, upos), SPuadd(upos))
         !           echo address
         IF (Spout >= 10) WRITE(Messu, *) " ref var", i, " at addr ", SPuadd(upos)
         IF (i == 1) THEN
            !           save type
            SPutyp(SPucnt) = loptyp
         ELSE IF (SPutyp(SPucnt)/=loptyp) THEN
            !           error - not same as other types
            echbuf = SPunam(upos)
            CALL omstc(i6, echbu1)
            CALL omsti(loptyp)
            echbuf = SPuvnm(SPucnt)
            CALL omstc(i6, echbu1)
            CALL omsti(SPutyp(SPucnt))
            sgrp = 42
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            errflg = 1
         END IF

         IF (errflg == 0) THEN
            !           fraction
            READ(btmp(17:21), 99003, ERR=210) SPufrc(upos)
            99003 FORMAT(f5.2)
            GOTO 220
            !             error - fraction is invalid
            210 echbuf = SPuvnm(SPucnt)
            CALL omstc(i6, echbu1)
            echbuf = SPunam(upos)
            CALL omstc(i6, echbu1)
            j = 21
            CALL omstc(j, btmp1)
            sgrp = 44
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            errflg = 1
            SPufrc(upos) = 0.0
            !             echo fraction
            220 IF (Spout >= 10) WRITE(Messu, *) "  fraction", i, " is", SPufrc(upos)

            !           action
            IF (btmp(23:26) == "MOVT") THEN
               !             act on total of this and next location
               SPuact(upos) = 1
            ELSE IF (btmp(23:26) == "MOV1") THEN
               !             act on value in this location, move remainder to next
               SPuact(upos) = 2
            ELSE IF (btmp(23:26) == "MOV2") THEN
               !             act on value in next location, move remainder to next
               SPuact(upos) = 3
            ELSE
               !             no action code
               SPuact(upos) = 0
            END IF
            !             echo action code
            IF (Spout >= 10) WRITE(Messu, *) "  action code", i, " is", SPuact(upos)

            IF ((i < count) .AND. (mod(i, 2) == 0)) THEN
               !             next user defined name record
               CALL getuci(i0, Key, Ucibuf)
               CALL getind(Key, indent)
               IF (indent > 0) THEN
                  !               reinsert indentation for continuation line
                  tbuff = Ucibuf
                  DO j = 1, indent
                     CALL chrins(i80, i3, space, tbuff1(1))
                     Ucibuf = tbuff
                  END DO
               END IF
            END IF
            !           increment position for details
            upos = upos + 1
         END IF
      END DO
   END IF

   IF (errflg == 0) THEN
      !       no errors in processing
      IF (Outlev > 2) THEN
         !         echo user name
         IF (SPucnt == 1) THEN
            !           echo header
            WRITE(Messu, 99004)

            !     + + + OUTPUT FORMATS + + +
            99004 FORMAT(/, " USER-DEFINED VARIABLE NAMES", /, /, "  UVNAME OPTYP", &
                  " VNAME  S1 S2 S3      ADDR ACT    FRAC")
         END IF

         DO upos = SPupos(SPucnt), SPupos(SPucnt + 1) - 1
            WRITE(Messu, 99005) SPuvnm(SPucnt), SPutyp(SPucnt), SPunam(upos), &
                  (SPusub(i, upos), i = 1, 3), SPuadd(upos), SPuact(upos), SPufrc(upos)
            99005 FORMAT(2X, a6, i6, 1X, a6, 3I3, i10, i4, f8.5)
         END DO
      END IF
   END IF

END SUBROUTINE pspuvn


SUBROUTINE pspact(Ucibuf, Messu, Msgfl, Sclu, Locdir, Sdatim, Edatim, Ndamon, Mxspbf, Mxspds, &
      Spdcnt, Delt, Curblk, Vacfst, Vaccnt, Mxvacc, Vrfadd, Vacadd, Spout, Llnpsp, &
      Firsth, Numhdr, Lrept, Spos, Spbf, Spbfr, Spbdat, Runwid)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinspec_ecount, &
         lospfl => crinspec_lospfl, &
         nopns => crinspec_nopns, &
         opntab => crinspec_opntab, &
         outlev => crinspec_outlev
   USE hspf_crintp_parameters, ONLY: maxopn
   USE hspf_vname_state, ONLY: optyl1
   USE hspf_special_condition_state, ONLY: cnduvq, &
         cndlnk, &
         blkcnt, &
         blkpos, &
         chncnd
   USE hspf_special_user_variable_state, ONLY: &
         spucnt, &
         spupos, &
         sputyp, &
         spusub, &
         spuadd, &
         spuact, &
         spufrc, &
         spuvnm, &
         spunam, &
         spuvn1
   USE hspf_special_quantity_state, ONLY: mxspvq, &
         nvqd, &
         uvqopx, &
         uvqadd, &
         uvqlag, &
         uvqnam, &
         uvqnm1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     read and process an old style special action from ucifl

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Locdir
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Mxspbf
   INTEGER, INTENT(IN) :: Mxspds
   INTEGER, INTENT(IN), DIMENSION(Mxspds) :: Spdcnt
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Curblk
   INTEGER, INTENT(IN), DIMENSION(10) :: Vacfst
   INTEGER, INTENT(IN), DIMENSION(10) :: Vaccnt
   INTEGER, INTENT(IN) :: Mxvacc
   INTEGER, INTENT(IN), DIMENSION(Mxvacc) :: Vrfadd
   INTEGER, INTENT(IN), DIMENSION(Mxvacc) :: Vacadd
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Llnpsp
   INTEGER, INTENT(INOUT) :: Firsth
   INTEGER, INTENT(INOUT) :: Numhdr
   INTEGER, INTENT(INOUT) :: Lrept
   INTEGER, INTENT(INOUT) :: Spos
   INTEGER, INTENT(OUT), DIMENSION(Llnpsp, Mxspbf) :: Spbf
   REAL, INTENT(OUT), DIMENSION(Llnpsp, Mxspbf) :: Spbfr
   INTEGER, INTENT(OUT), DIMENSION(Mxspbf) :: Spbdat
   INTEGER, INTENT(INOUT) :: Runwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIBUF - buffer containing current record from uci file
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number of file containing error text
   !     SCLU   - cluster in file containing error text
   !     LOCDIR - specs method(s) available for spec. actions input
   !              0 - variable name required;
   !              1 - either variable name or address required;
   !              2 - address required
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     NDAMON - no. of days in each month of calendar year
   !     MXSPBF - max size of special actions buffer
   !     MXSPDS - maximum number of distributions
   !     SPDCNT - count of fractions for this distribution
   !     DELT   - simulation interval in minutes
   !     CURBLK - current logic block
   !     VACFST - first variable accumulator reference for each operation type
   !     VACCNT - number of variable accumulator references for each operation type
   !     MXVACC - maximum number of variable accumulator references
   !     VRFADD - variable accumulator reference addresses
   !     VACADD - variable accumulator addresses
   !     SPOUT  - runtime Special Action output level
   !     LLNPSP - local length of special action in buffer
   !     FIRSTH - index of first header for upcoming action line
   !     NUMHDR - number of header lines for upcoming action line
   !     LREPT  - number of times last action was repeated
   !     SPOS   - position in special actions instr buffer
   !     SPBF   - special action instruction buffer (integer version)
   !     SPBFR  - special action instruction buffer (real version)
   !     SPBDAT - special action instruction date
   !     RUNWID - maximum run span width allowed by user-defined variable
   !              quantities - 0 if no restrictions

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCK- SPEC + + +
   !     user defined variable names
   !     conditions
   !     user defined variable quantity definitions

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: blank
   CHARACTER(4), DIMENSION(25), SAVE :: cactcd
   CHARACTER(2), DIMENSION(6), SAVE :: codes
   INTEGER, SAVE :: decp, i0, i2, i5, i6, i60, rlen, sdig
   INTEGER, DIMENSION(4), SAVE :: tcmin

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: accadd, actcd, actuvq, addr, alldel, bgrp, cndind, dif1, dif2, dsind, dspos, errflg, &
         hdrnum, hdrptr, i, ichain, imax, imin, ival, movflg, numinc, oecnt, sgrp, tactcd, &
         topfst, toplst, toptyp, typcod, ukwdno, upos, uvq, uvqind, xkwdno
   CHARACTER(10) :: cactvl
   CHARACTER(1), DIMENSION(3) :: cacus1
   CHARACTER(3) :: cacusr
   CHARACTER(1), DIMENSION(6) :: copty1, obuf1
   CHARACTER(6) :: coptyp, obuff, uvname, vname
   CHARACTER(2), DIMENSION(2) :: ctcode
   INTEGER, DIMENSION(5) :: datim, exdat
   CHARACTER(1), DIMENSION(120) :: echbu1
   CHARACTER(120) :: echbuf
   INTEGER, DIMENSION(3) :: nsub
   REAL :: rval, trval
   INTEGER, DIMENSION(2) :: tcode, tstep

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(coptyp, copty1(1)), (echbuf, echbu1)
   EQUIVALENCE(cacusr, cacus1), (obuff, obuf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i2, i5, i6, i60/0, 2, 5, 6, 60/
   DATA cactcd/"=   ", "+=  ", "-=  ", "*=  ", "/=  ", "MIN ", "MAX ", "ABS ", "INT ", "^=  ", &
         "LN  ", "LOG ", "MOD ", "SIN ", "COS ", "TAN ", "COT ", "SEC ", "CSC ", "ASN ", "ACS ", &
         "ATN ", "MOVT", "MOV1", "MOV2"/
   DATA codes/"  ", "MI", "HR", "DY", "MO", "YR"/
   DATA rlen, sdig, decp/10, 5, -5/
   DATA tcmin/0, 1, 60, 1440/
   DATA blank/"      "/

   !  + + + EXTERNALS + + +
   EXTERNAL ckrwid, cktcod, copyi, decchx, diftim, exdate, lftstr, mkaddr, mkquan, omsg, omstc, &
         omsti, qupcas, spnxdt, stdate, toptno

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     assume no error
   errflg = 0
   bgrp = 106

   !     get needed info from uci record buffer
   READ(Ucibuf, 99001, ERR=100) coptyp, topfst, toplst, ctcode(1), tstep(1), (datim(i), i = 1, 5), &
         dsind, typcod, cacusr, cactvl, ctcode(2), tstep(2), numinc

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(2X, a6, i3, i4, a2, i3, i4, 4(1X, i2), 2I2, 2X, 15X, a3, a10, 1X, a2, 1X, 2I3)
   GOTO 200
   !       error - read format error
   100 echbuf = Ucibuf
   i = 80
   CALL omstc(i, echbu1)
   sgrp = 10
   CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
   errflg = 1
   !       echo initial read
   200 IF (Spout >= 10) WRITE(Messu, *) ":", coptyp, ":", topfst, toplst, ":", ctcode(1), ":", &
         tstep(1), (datim(i), i = 1, 5), dsind, typcod, ":", cacusr, &
         ":", ctcode(2), ":", tstep(2), numinc

   IF (errflg == 0) THEN
      !       check operation type and store in integer version
      toptyp = chkstr(i6, i60, copty1, OPtyl1)
      IF (toptyp <= 0) THEN
         !         error - operation type not recognized
         errflg = 1
      ELSE IF (LOspfl(toptyp) == 0) THEN
         !         error - specified operation type not supported for spec actions
         errflg = 1
      END IF
      IF (errflg == 1) THEN
         !         write error message
         i = 6
         CALL omstc(i, copty1)
         sgrp = 11
         CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         toptyp = 0
      END IF
      !         echo operation type
      IF (Spout >= 10) WRITE(Messu, *) "  operation type", toptyp
   END IF

   IF (errflg == 0) THEN
      !       check that specified operation-type range is valid
      oecnt = ECount
      CALL toptno(Messu, Msgfl, topfst, toplst, ECount)
      !         an error was found
      IF (oecnt/=ECount) errflg = 1
      !         echo target operation range
      IF (Spout >= 10) WRITE(Messu, *) "  topfst,toplst", topfst, toplst
   END IF

   DO i = 1, 2
      !       check time units code
      CALL cktcod(ctcode(i), Messu, Msgfl, Sclu, ECount, errflg, tcode(i))
      !         echo time code
      IF (Spout >= 10) WRITE(Messu, *) "  time code", tcode(i)

      IF (errflg == 0) THEN
         IF ((i == 1) .AND. (tcode(i) > 4)) THEN
            !           error - tcode cannot be months or years for deferral
            CALL omstc(i2, ctcode(1))
            sgrp = 12
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
            errflg = 1
         ELSE
            !           check time step
            !             repeat time step defaults to one
            IF ((tstep(i) == 0) .AND. (i == 2)) tstep(i) = 1
            !           timestep
            IF (tstep(i) < 0) THEN
               CALL omsti(tstep(i))
               sgrp = 16
               CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
               errflg = 1
            END IF
            !             echo time step
            IF (Spout >= 10) WRITE(Messu, *) "  time step", tstep
         END IF
      END IF
   END DO

   IF ((errflg == 0) .AND. (tstep(1) > 0)) THEN
      !       convert deferral time code and step to minutes
      alldel = -tstep(1) * (tcmin(tcode(1)))
   ELSE
      !       no deferral
      alldel = 0
   END IF

   IF (errflg == 0) THEN
      !       check parameters, first type code
      !         default to real
      IF (typcod == 0) typcod = 3
      imin = 2
      imax = 4
      IF ((typcod < imin) .OR. (typcod > imax)) THEN
         !         error - bad type code
         CALL omsti(typcod)
         CALL omsti(imin)
         CALL omsti(imax)
         sgrp = 13
         CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         errflg = 1
      END IF
      !         echo type code
      IF (Spout >= 10) WRITE(Messu, *) "  type code", typcod
      !       number of times to repeat
      !         number of repeats defaults to one
      IF (numinc == 0) numinc = 1
      IF (numinc < 1) THEN
         !         error - repeat value was negative
         CALL omsti(numinc)
         sgrp = 15
         CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         errflg = 1
      END IF
      !         echo number of repeats
      IF (Spout >= 10) WRITE(Messu, *) "  number of repeats", numinc
   END IF

   IF (errflg == 0) THEN
      !       read value - format depends on type.
      rval = 0.0
      ival = 0
      actuvq = 0
      i = MXSPVQ * 6
      !       write (MESSU,*) 'Before MKQUAN for ACTUVQ:SPOUT',SPOUT
      CALL mkquan(Messu, Msgfl, Sclu, i, UVqnm1, NVqd, typcod, Spout, cactvl, errflg, ECount, &
            ival, rval, actuvq)
      IF (Spout >= 10) THEN
         !         echo action info
         IF (actuvq/=0) THEN
            !           variable
            WRITE(Messu, *) "  action uvq", actuvq
         ELSE IF (typcod == 2) THEN
            !           integer
            WRITE(Messu, *) "  action value", ival
         ELSE
            !           real
            WRITE(Messu, *) "  action value", rval
         END IF
      END IF
   END IF

   IF ((errflg == 0) .AND. (Runwid/=1)) THEN
      !       check for tighter run width restriction
      !         echo mesage for beginning of run width check
      IF (Spout >= 10) WRITE(Messu, *) "  Beginning to calculate RUNWID", Runwid
      IF (actuvq > 0) THEN
         !         check action quantity
         !           base variable is in osv, not workspace
         IF (UVqopx(actuvq) > 0) CALL ckrwid(UVqopx(actuvq), UVqlag(actuvq), coptyp, topfst, &
               toplst, MAXOPN, OPntab, NOpns, Runwid)
      END IF
      IF ((Curblk > 0) .AND. (Runwid/=1)) THEN
         !         check all logic chains for current logic block

         ichain = 1
         !           do-while no more links
         220 cndind = CHncnd(BLkpos(Curblk) + ichain - 1)
         IF (cndind > 0) THEN
            Loop_1_1: DO
               !             check chain
               !               check user-defined quantities in individual condition
               IF ((cndind > 0) .AND. (Runwid/=1)) THEN
                  !                 find index of possible user-defined quantities
                  DO i = 1, 2
                     !                   check comparison values
                     uvqind = CNduvq(i, cndind)
                     IF (uvqind > 0) THEN
                        !                     quantity is a user-defined variable quantity
                        !                       base variable is in osv, not workspace
                        IF (UVqopx(uvqind) > 0) CALL ckrwid(UVqopx(uvqind), UVqlag(uvqind), &
                              coptyp, topfst, toplst, MAXOPN, OPntab, NOpns, Runwid)
                     END IF
                  END DO
               END IF

               !               check link
               cndind = CNdlnk(cndind)
               !             end of do-until loop on links
               IF ((cndind <= 0) .OR. (Runwid == 1)) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
         !             echo message for end of run width calculating
         IF (Spout >= 10) WRITE(Messu, *) "  Finished calculating RUNWID", Runwid

         !         end if do-until loop on chains
         ichain = ichain + 1
         IF ((ichain <= BLkcnt(Curblk)) .AND. (Runwid/=1)) GOTO 220
      END IF
   END IF

   IF (errflg == 0) THEN
      !       action code

      READ(cacusr, 99002, ERR=250) actcd
      99002 FORMAT(i3)
      !       number was input

      !       check action code
      imin = 1
      imax = 25
      IF ((actcd < imin) .OR. (actcd > imax)) THEN
         !         error - bad action code
         CALL omsti(actcd)
         CALL omsti(imin)
         CALL omsti(imax)
         sgrp = 14
         CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         errflg = 1
      END IF
      GOTO 300

      !       character was input - left justify, make uppercase, and evaluate
      250 i = 3
      CALL lftstr(i, cacus1)
      CALL qupcas(i, cacus1)
      actcd = 0
      DO i = 1, 22
         !           found character action code
         IF (cacusr == cactcd(i)(1:3)) actcd = i
      END DO
      IF (actcd == 0) THEN
         !         error - bad character action code
         i = 3
         CALL omstc(i, cacus1)
         sgrp = 9
         CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         errflg = 1
      END IF

      !         echo action code
      300 IF (Spout >= 10) WRITE(Messu, *) "  action code", actcd
   END IF

   IF ((errflg == 0) .AND. (dsind/=0)) THEN
      !       check distribution stuff
      IF ((dsind <= 0) .OR. (dsind >= Mxspds)) THEN
         !         distribution number out of range
         dspos = 0
         !         index in allowable range
      ELSE IF (Spdcnt(dsind) == 0) THEN
         !           a distribution does not exist
         dspos = 0
      ELSE
         !           start with first fraction
         dspos = 1
      END IF
      IF (dspos == 0) THEN
         !         problem with distribution
         CALL omsti(dsind)
         sgrp = 17
         CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         errflg = 1
      END IF
   ELSE
      !       no distribution for this action
      dspos = 0
   END IF
   !       echo distribution index
   IF (Spout >= 10) WRITE(Messu, *) "  distribution ID", dsind

   IF (errflg == 0) THEN
      IF (SPucnt > 0) THEN
         !         check for user defined name
         READ(Ucibuf(43:48), 99003) uvname
         99003 FORMAT(a6)
         obuff(1:6) = uvname
         ukwdno = chkstr(i6, SPucnt, obuf1, SPuvn1)
         IF (ukwdno/=0) THEN
            !           the variable specified is user defined
            !             echo uvname index
            IF (Spout >= 10) WRITE(Messu, *) "  user defined target variable:", ukwdno

            IF (SPutyp(ukwdno) == 0) THEN
               !             target variable is in workspace
               toptyp = 0
            ELSE IF (toptyp/=SPutyp(ukwdno)) THEN
               !             wrong operation type
               echbuf(1:6) = Ucibuf(43:48)
               echbuf(7:12) = coptyp
               i = 12
               CALL omstc(i, echbu1)
               sgrp = 18
               CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
               errflg = 1
            END IF
         END IF
      ELSE
         !         no user names available
         ukwdno = 0
      END IF
      IF (ukwdno == 0) THEN
         !         need to determine address
         CALL mkaddr(Locdir, Ucibuf(43:57), Messu, Msgfl, Sclu, bgrp, toptyp, errflg, vname, nsub, &
               addr)
         !           echo address of target variable
         IF (Spout >= 10) WRITE(Messu, *) "  PSPACT target address", addr
      END IF
   END IF

   IF (errflg == 0) THEN
      !       process headers
      hdrptr = Firsth
      hdrnum = Numhdr
      Numhdr = 0
      Firsth = 0
      Lrept = numinc
   END IF

   IF (errflg == 0) THEN
      Loop_1_4: DO
         !       process dates
         !       loop here for repeat instruction
         IF (datim(1) == 0) THEN
            !           action is undated
            IF (numinc > 1) THEN
               !             error - undated action doesn't need to be repeated
               CALL omsti(numinc)
               sgrp = 19
               CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
               errflg = 1
            ELSE IF (dsind/=0) THEN
               !             error - undated action cannot be distributed
               CALL omsti(dsind)
               sgrp = 20
               CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
               errflg = 1
            ELSE IF (actcd >= 23) THEN
               !             error - undated action incompatible with MOV* action
               WRITE(obuff, 99005) uvname
               i = 6
               CALL omstc(i, obuf1(1))
               CALL omsti(actcd)
               sgrp = 21
               CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
               errflg = 1
            ELSE IF (Curblk > 0) THEN
               !             undated conditional - check if deferral is specified
               IF (alldel < 0) THEN
                  !               error - undated action cannot be deferred
                  sgrp = 22
                  CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                  errflg = 1
               END IF
            END IF
            IF (errflg == 0) THEN
               !             store delt as flag and temporarily use run start date
               alldel = Delt
               CALL copyi(i5, Sdatim, datim)
            END IF
            !             echo undated message
            IF (Spout >= 10) WRITE(Messu, *) "  undated, alldel", alldel, " datim", &
                  (datim(i), i = 1, 5)
         ELSE
            !           check supplied date/time and convert to internal format
            oecnt = ECount
            CALL stdate(Ndamon, Messu, Msgfl, ECount, datim)
            !             an error was found
            IF (oecnt/=ECount) errflg = 1
            !             echo date
            IF (Spout >= 10) WRITE(Messu, *) "  date", datim
         END IF

         IF (errflg == 0) THEN
            !           if the time for this entry is outside run span, ignore it
            CALL diftim(Sdatim, datim, Ndamon, dif1)
            CALL diftim(datim, Edatim, Ndamon, dif2)
            !             echo time differences
            IF (Spout >= 10) WRITE(Messu, *) "      DIF1:", dif1, dif2
            IF ((dif1 >= 0) .AND. (dif2 >= 0)) THEN
               !             this entry in run span, echo and save instruction
               !             local copy of user defined variable index
               xkwdno = ukwdno
               IF (ukwdno > 0) upos = SPupos(ukwdno)
               !             assume no movement between locations
               movflg = 0
               !               may loop thru variables referenced by user variables
               305 IF (xkwdno/=0) THEN
                  !                 user defined variable name
                  IF (SPutyp(ukwdno) == 0) THEN
                     !                   target variable is in workspace
                     vname = SPuvnm(upos)
                     nsub(1) = 0
                     nsub(2) = 0
                     nsub(3) = 0
                  ELSE
                     !                   osv variable
                     vname = SPunam(upos)
                     nsub(1) = SPusub(1, upos)
                     nsub(2) = SPusub(2, upos)
                     nsub(3) = SPusub(3, upos)
                  END IF
                  addr = SPuadd(upos)
                  !                   adjust value by fraction
                  IF (typcod >= 3) trval = rval * SPufrc(upos)
                  IF (SPuact(upos) >= 1) THEN
                     !                   need to move between values
                     IF (dsind/=0) THEN
                        !                     movement not compatible with distribution
                        sgrp = 23
                        CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                        errflg = 1
                     END IF
                     IF (Curblk/=0) THEN
                        !                     check condition for deferral on failure
                        IF (alldel < 0) THEN
                           !                       movement not compatible with deferral on
                           ! condition
                           !                       failure
                           sgrp = 24
                           CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                           errflg = 1
                        END IF
                     END IF
                     IF (errflg == 0) THEN
                        !                     movement is ok - modify instruction
                        tactcd = SPuact(upos) + 22
                        trval = SPufrc(upos)
                        movflg = 1
                     END IF
                  ELSE
                     !                   use general action code from instruction
                     tactcd = actcd
                  END IF
                  upos = upos + 1
                  !                   all done user defined name
                  IF (upos >= SPupos(xkwdno + 1)) xkwdno = 0
               ELSE
                  !                 not user defined - no adjustment to action code or value
                  tactcd = actcd
                  !                   real or double precision
                  IF (typcod >= 3) trval = rval
               END IF

               !               check for accumulator address
               accadd = 0
               IF ((tactcd == 2) .AND. (toptyp > 0)) THEN
                  !                 check this "increment" action to see if it requires
                  !                 updating an accumulator
                  IF (Vacfst(toptyp) > 0) THEN
                     !                   there are accumulators defined for this operation type
                     i = Vacfst(toptyp) - 1
                     imax = i + Vaccnt(toptyp)
                     Loop_2_2: DO
                        i = i + 1
                        !                       this action must be accumulated in osv
                        IF (addr == Vrfadd(i)) accadd = Vacadd(i)
                        IF ((accadd/=0) .OR. (i >= imax)) EXIT Loop_2_2
                     END DO Loop_2_2
                  END IF
               END IF

               !               echo and store an individual action in the buffer
               Spos = Spos + 1
               !                 echo instruction position
               IF (Spout >= 10) WRITE(Messu, *) "   save at:", Spos

               IF (OUtlev > 2) THEN
                  !                 echo instruction
                  IF (Spos == 1) THEN
                     !                   details echo header
                     WRITE(Messu, 99006)
                     99006 FORMAT(/, " ACTION DEFINITIONS", /, &
                           "   OPERATION       DEFERRAL DATE AND TIME     TYPE", &
                           "  DIST VARIABLE SUBSCRPTS        ADDR   ACT      VALUE", /, &
                           "   TYPE     #   # STEP CODE YEAR/MO/DY HR:MN  CODE", &
                           "       NAME   #1 #2 #3                 CODE")
                  END IF

                  !                 convert time to external format
                  CALL exdate(datim, exdat)
                  IF (movflg <= 1) THEN
                     !                   full output
                     WRITE(echbuf, 99007) coptyp, topfst, toplst, tstep(1), codes(tcode(1)), &
                           exdat, typcod, dsind, addr, cactcd(tactcd)
                     99007 FORMAT(2X, a6, i4, i4, 1X, i4, 3X, a2, 1X, i4, 4(1X, i2), 2X, i4, 2X, &
                           i4, 21X, i10, 2X, a4)
                     IF (actuvq >= 1) THEN
                        !                     user-defined variable quantity
                        WRITE(echbuf(98:103), 99005) UVqnam(actuvq)
                     ELSE IF (typcod == 2) THEN
                        !                     integer
                        WRITE(echbuf(94:103), 99008) ival
                        99008 FORMAT(i10)
                     ELSE
                        !                     real or double
                        CALL decchx(trval, rlen, sdig, decp, echbu1(94))
                     END IF
                     !                     partial output next time
                     IF (movflg == 1) movflg = 2
                  ELSE
                     !                   partial output with second variable of move
                     WRITE(echbuf, 99009) addr
                     99009 FORMAT(76X, i10)
                     !                   partial output complete
                     movflg = 0
                  END IF

                  IF (vname/=blank) THEN
                     !                   output variable name
                     echbuf(57:62) = vname
                     !                     at least one subscript
                     IF (nsub(1) >= 1) WRITE(echbuf(63:65), 99010) nsub(1)
                     !                     at least two subscripts
                     IF (nsub(2) >= 1) WRITE(echbuf(66:68), 99010) nsub(2)
                     !                     at least three subscripts
                     IF (nsub(3) >= 1) WRITE(echbuf(69:71), 99010) nsub(3)
                  END IF
                  !                 write the echo buffer
                  WRITE(Messu, 99011) echbuf
                  99011 FORMAT(" ", a120)
               END IF

               IF (addr < 0) THEN
                  !                 target variable is in workspace
                  uvq = 0
                  Loop_2_3: DO
                     uvq = uvq + 1
                     IF (uvq <= NVqd) THEN
                        !                     check this
                        !                       put index into last subscript with negative value
                        IF ((UVqopx(uvq) == 0) .AND. (addr == UVqadd(uvq))) nsub(3) = -uvq
                     END IF
                     IF ((nsub(3)/=0) .OR. (uvq >= NVqd)) THEN

                        IF (nsub(3) == 0) THEN
                           !                   error - no uvquan found at target address
                           WRITE(obuff, 99005) uvname
                           i = 6
                           CALL omstc(i, obuf1(1))
                           i = -addr
                           CALL omsti(i)
                           sgrp = 29
                           CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                           errflg = 1
                        END IF
                        EXIT Loop_2_3
                     END IF
                  END DO Loop_2_3
               END IF

               !               save instruction in memory
               IF (alldel <= 0) THEN
                  !                 dated
                  DO i = 1, 5
                     Spbf(i, Spos) = datim(i)
                  END DO
               ELSE
                  !                 undated
                  DO i = 1, 5
                     Spbf(i, Spos) = 0
                  END DO
               END IF
               Spbf(6, Spos) = typcod
               Spbf(7, Spos) = addr
               Spbf(8, Spos) = tactcd
               IF (typcod == 2) THEN
                  !                 integer type
                  Spbf(9, Spos) = ival
               ELSE
                  !                 real or double precision
                  Spbfr(9, Spos) = trval
               END IF
               READ(vname, 99004) Spbf(10, Spos), Spbf(11, Spos)
               Spbf(12, Spos) = nsub(1)
               Spbf(13, Spos) = nsub(2)
               Spbf(14, Spos) = nsub(3)
               READ(coptyp, 99004) Spbf(15, Spos), Spbf(16, Spos)
               Spbf(17, Spos) = topfst
               Spbf(18, Spos) = toplst
               !               distribution index
               Spbf(19, Spos) = dsind
               !               current positon within distribution
               Spbf(20, Spos) = dspos
               !               deferred fraction of distribuiton
               Spbfr(21, Spos) = 0.0
               !               logic block
               Spbf(22, Spos) = Curblk
               !               uvquan for action value
               Spbf(23, Spos) = actuvq
               !               tstep for continuous action or deferral
               Spbf(24, Spos) = alldel
               !               address for accumulator
               Spbf(25, Spos) = accadd
               !               uci order key for sorting mixed dated and undated actions
               Spbf(26, Spos) = Spos
               !               pointer to first header line in buffer
               Spbf(27, Spos) = hdrptr
               !               number of header lines in buffer
               Spbf(28, Spos) = hdrnum
               !               initialize footer pointers
               Spbf(29, Spos) = 0
               Spbf(30, Spos) = 0
               !               offset from beginning of run - will be zero for undated
               Spbdat(Spos) = dif1
               !             loop back for more references from user defined name
               IF (xkwdno > 0) GOTO 305
               !             this date is not active
            ELSE IF (Lrept > 1) THEN
               !               don't repeat footer for this action
               Lrept = Lrept - 1
            END IF
            !           one less action to do
            numinc = numinc - 1
            IF (numinc > 0) THEN
               CALL spnxdt(tcode(2), tstep(2), i0, datim)
               !               echo new date for repeated action
               IF (Spout >= 10) WRITE(Messu, *) "     new DATIM:", datim, numinc
            END IF
         END IF
         IF ((numinc <= 0) .OR. (errflg/=0)) EXIT Loop_1_4
      END DO Loop_1_4
   END IF
   99004 FORMAT(a4, a2)

   !     + + + OUTPUT FORMATS + + +
   99005 FORMAT(a6)
   99010 FORMAT(i3)

END SUBROUTINE pspact


SUBROUTINE cktcod(Ctcode, Messu, Msgfl, Sclu, Ecount, Errflg, Tcode)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     ckeck a character time code and return its integer value,
   !     report error if problem

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(2), INTENT(IN) :: Ctcode
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Errflg
   INTEGER, INTENT(INOUT) :: Tcode

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CTCODE - character time code
   !     MESSU  - unit number of file to write error message on
   !     MSGFL  - unit number of file containing error text
   !     SCLU   - cluster in file containing error text
   !     TCODE  - integer time code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(2) :: ctcod1
   INTEGER :: i, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cvarar, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ctcode == "  ") THEN
      !       default to minutes
      Tcode = 2
   ELSE IF (Ctcode == "MI") THEN
      !       minutes
      Tcode = 2
   ELSE IF (Ctcode == "HR") THEN
      !       hours
      Tcode = 3
   ELSE IF (Ctcode == "DY") THEN
      !       days
      Tcode = 4
   ELSE IF (Ctcode == "MO") THEN
      !       months
      Tcode = 5
   ELSE IF (Ctcode == "YR") THEN
      !       years
      Tcode = 6
   ELSE
      !       bad value
      Tcode = -1
      i = 2
      CALL cvarar(i, Ctcode, i, ctcod1)
      CALL omstc(i, ctcod1)
      CALL omsti(Tcode)
      sgrp = 6
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      Errflg = 1
   END IF

END SUBROUTINE cktcod


SUBROUTINE mkaddr(Locdir, Inpbuf, Messu, Msgfl, Sclu, Bgrp, Toptyp, Errflg, Vname, Nsub, Addr)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinspec_ecount, &
         lonam => crinspec_lonam, &
         lonum => crinspec_lonum, &
         vdim => crinspec_vdim, &
         vloc => crinspec_vloc
   USE hspf_vname_state, ONLY: vnaml1
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Locdir
   CHARACTER(15), INTENT(IN) :: Inpbuf
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Bgrp
   INTEGER, INTENT(INOUT) :: Toptyp
   INTEGER, INTENT(INOUT) :: Errflg
   CHARACTER(6), INTENT(INOUT) :: Vname
   INTEGER, INTENT(INOUT), DIMENSION(3) :: Nsub
   INTEGER, INTENT(INOUT) :: Addr
   !
   ! Local variable declarations
   !
   CHARACTER(6) :: blank, cwrksp
   INTEGER, EXTERNAL :: chkstr
   CHARACTER(15) :: chstr
   CHARACTER(1), DIMENSION(15) :: chstr1
   CHARACTER(3), DIMENSION(3) :: csub
   INTEGER :: i, i0, i6, ind, loptyp, sgrp, size, srange, subcn1, subcn2, subfg, vkwdno
   EXTERNAL omsg, omstc, omsti, tagval
   !
   ! End of declarations
   !

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LOCDIR - specs method(s) available for spec. actions input
   !              0 - variable name required;
   !              1 - either variable name or address required;
   !              2 - address required
   !     INPBUF - buffer containing variable name portion of current record
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number of file containg HSPF message text
   !     SCLU   - cluster in file containing error text
   !     TOPTYP - operation type, 0 means look to find it
   !     ERRFLG - flag indicating whether an error has occurred processing line
   !     VNAME  - variable name
   !     NSUB   - subscripts associated with variable name
   !     ADDR   - address of location specified

   !     + + + COMMON BLOCK- SPEC + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize
   i6 = 6
   i0 = 0
   blank = "      "
   cwrksp = "WORKSP"

   !     read variable name
   READ(Inpbuf, 99001) Vname, csub

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a6, 3A3)

   IF (Vname(1:3)/=blank(1:3)) THEN
      !       read subscripts
      DO i = 1, 3
         READ(csub(i), 99002, ERR=20) Nsub(i)
         99002 FORMAT(i3)
         !           number read okay
         CYCLE
         !         not a valid number - try reading as a character tag
         20 CALL tagval(csub(i)(2:3), i0, Messu, Msgfl, Sclu, Bgrp, ECount, Nsub(i))
         !           an invalid tag was specified as subscript
         IF (Nsub(i) == -999) Errflg = 1
      END DO
   END IF

   IF (Errflg == 0) THEN
      !       continue processing
      IF (Vname == cwrksp) THEN
         !         variable is in workspace
         subfg = 0
         DO i = 1, 3
            !             error - negative subscript
            IF (Nsub(i) < 0) subfg = 1
         END DO
         IF (subfg == 1) THEN
            !           error - at least one of the specified
            !           subscripts exceeds the corresponding
            !           dimension of the variable array
            chstr(1:6) = Vname
            CALL omstc(i6, chstr1)
            sgrp = 5
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
            Addr = -999
            Errflg = 1
         ELSE IF (Nsub(1) == 0) THEN
            !           error - number of nonzero subscripts specified
            !           does not correspond to number of dimensions of
            !           variable
            chstr(1:6) = Vname
            CALL omstc(i6, chstr1)
            i = 3
            CALL omsti(i)
            sgrp = 4
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
            Addr = -999
            Errflg = 1
         ELSE
            !           compute address from as many subscripts as are found
            Addr = -Nsub(1)
            !             second subscript
            IF (Nsub(2) > 1) Addr = Addr - 1000 * Nsub(2)
            !             third subscript
            IF (Nsub(3) > 1) Addr = Addr - 1000000 * Nsub(3)
         END IF
      ELSE IF (Vname(1:3) == blank(1:3)) THEN
         !         assume user has supplied address
         IF (Locdir == 0) THEN
            !           error - attempting to read an address when the
            !           variable name is required
            sgrp = 1
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
            Addr = -999
            Errflg = 1
         ELSE
            !           read address directly from the ucifl (old format)
            READ(Inpbuf, 99003, ERR=30) Addr
            99003 FORMAT(i8)
            RETURN
            !             read format error
            30 i = 15
            chstr = Inpbuf
            CALL omstc(i, chstr1)
            sgrp = 8
            CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
            Addr = -999
            Errflg = 1
         END IF
      ELSE IF (Locdir == 2) THEN
         !         error - attempting to read a variable name when
         !         the address is required
         sgrp = 2
         CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
         Addr = -999
         !         fill in name and subs with dummy walues
         Vname = blank
         Nsub(1) = 0
         Nsub(2) = 0
         Nsub(3) = 0
         Errflg = 1
      ELSE
         !         search variable name library for the input name
         loptyp = 0
         Loop_1_1: DO
            IF (Toptyp == 0) THEN
               !             try the next type
               loptyp = loptyp + 1
            ELSE
               !             try the specified type
               loptyp = Toptyp
            END IF
            ind = LOnam(loptyp)
            IF (ind > 0) THEN
               !             the library exists- check it
               chstr = Vname
               ind = (ind - 1) * 6 + 1
               vkwdno = chkstr(i6, LOnum(loptyp), chstr1, VNaml1(ind))
            ELSE
               !             no library, cant determine name
               vkwdno = 0
            END IF
            IF (Toptyp/=0 .OR. vkwdno/=0 .OR. loptyp >= 10) THEN

               !           found the name, save the operation type
               IF (Toptyp == 0 .AND. vkwdno/=0) Toptyp = loptyp

               IF (vkwdno == 0) THEN
                  !           error - variable name not found in vnamlb
                  chstr(1:6) = Vname
                  CALL omstc(i6, chstr1)
                  sgrp = 3
                  CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                  Addr = -999
                  Errflg = 1
               ELSE
                  !           variable name found - correct index and check subscripts
                  !           if the first subscript is negative, the variable is
                  !           double precision.  If it is -1, then it takes no subscripts
                  vkwdno = vkwdno + LOnam(Toptyp) - 1
                  subfg = 0
                  subcn1 = 0
                  subcn2 = 0
                  DO i = 1, 3
                     !               default to one
                     IF ((VDim(i, vkwdno)/=0) .AND. (VDim(i, vkwdno)/=-1) .AND. (Nsub(i) == 0)) THEN
                        Nsub(i) = 1
                     END IF
                     !               count this nonzero subscript
                     IF (Nsub(i) >= 1) subcn1 = subcn1 + 1
                     !               count this nonzero possible subscript
                     IF ((VDim(i, vkwdno)/=0) .AND. (VDim(i, vkwdno)/=-1)) subcn2 = subcn2 + 1
                     IF (VDim(i, vkwdno) == -1) THEN
                        !               double precision - no subscripts
                        srange = 0
                     ELSE
                        !               subscript needed
                        srange = abs(VDim(i, vkwdno))
                     END IF
                     !               this subscript is out of range
                     IF (Nsub(i) > srange) subfg = 1
                  END DO
                  IF (subcn1/=subcn2) THEN
                     !             error - number of nonzero subscripts specified
                     !             does not correspond to number of dimensions of
                     !             variable
                     chstr(1:6) = Vname
                     CALL omstc(i6, chstr1)
                     CALL omsti(subcn2)
                     sgrp = 4
                     CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                     Addr = -999
                     Errflg = 1
                  ELSE IF (subfg > 0) THEN
                     !             error - at least one of the specified
                     !             subscripts exceeds the corresponding
                     !             dimension of the variable array
                     chstr(1:6) = Vname
                     CALL omstc(i6, chstr1)
                     sgrp = 5
                     CALL omsg(Messu, Msgfl, Sclu, sgrp, ECount)
                     Addr = -999
                     Errflg = 1
                  ELSE
                     !             looks good, set base address
                     Addr = VLoc(vkwdno)
                     IF (VDim(1, vkwdno) < 0) THEN
                        !               negative first subscript means double precision
                        size = 2
                     ELSE
                        !               integer or real
                        size = 1
                     END IF
                     IF (subcn2 == 1) THEN
                        !               one dimensional array
                        Addr = Addr + size * (Nsub(1) - 1)
                     ELSE IF (subcn2 == 2) THEN
                        !               two dimensional array
                        Addr = Addr + size * (Nsub(1) - 1 + abs(VDim(1, vkwdno)) * (Nsub(2) - 1))
                     ELSE IF (subcn2 == 3) THEN
                        !               three dimensional array
                        Addr = Addr + size * (Nsub(1) - 1 + abs(VDim(1, vkwdno)) * &
                              ((Nsub(2) - 1) + abs(VDim(2, vkwdno)) * (Nsub(3) - 1)))
                     END IF
                  END IF
               END IF
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE mkaddr


SUBROUTINE spnxdt(Tcode, Tstep, Intfg, Datim)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     increment hspf format date

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Intfg
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datim

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TCODE  - time code
   !     TSTEP  - time step
   !     INTFG  - internal date flag - 0: external format date, 1: internal
   !     DATIM  - current special action date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: carry, donfg, dpm, i, stpos
   INTEGER, DIMENSION(5) :: curdat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     make working copy
   DO i = 1, 5
      curdat(i) = Datim(i)
   END DO

   !     increment time

   carry = Tstep
   stpos = Tcode - 1
   !     add the time, not changing insig. parts
   SELECT CASE (stpos)
   CASE (1)
   CASE (2)
      GOTO 100
   CASE (3)
      GOTO 200
   CASE (4)
      !       months

      !       add months carried
      curdat(2) = curdat(2) + carry

      !       determine years to carry
      carry = (curdat(2) - 1) / 12

      !       subtract years carried
      curdat(2) = curdat(2) - (carry * 12)

      !       years
      IF (carry/=0) curdat(1) = curdat(1) + carry
      GOTO 300
   CASE (5)
      curdat(1) = curdat(1) + carry
      GOTO 300
   END SELECT

   !       minutes

   !       add minutes carried
   curdat(5) = curdat(5) + carry

   !       determine extra hours to carry
   carry = (curdat(5) - 1) / 60

   !       subtract extra hours from minutes
   curdat(5) = curdat(5) - (carry * 60)

   IF (carry == 0) GOTO 300
   !       hours

   !       add hours carried
   100 curdat(4) = curdat(4) + carry

   !       determine extra days to carry
   carry = (curdat(4) - 1) / 24

   !       subtract extra days from hours
   curdat(4) = curdat(4) - (carry * 24)

   IF (carry == 0) GOTO 300
   !       days

   !       add days carried
   200 curdat(3) = curdat(3) + carry

   donfg = 0
   Loop_1_1: DO
      !       do-until loop
      dpm = daymon(curdat(1), curdat(2))
      IF (curdat(3) > dpm) THEN

         !           subtract month from days
         curdat(3) = curdat(3) - dpm

         !           add month
         curdat(2) = curdat(2) + 1
         IF (curdat(2) > 12) THEN
            !             new year
            curdat(1) = curdat(1) + 1
            curdat(2) = 1
         END IF
      ELSE
         donfg = 1
      END IF
      IF (donfg/=0) THEN

         !       years updated already, so done
         carry = 0
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !     end computed go to

   300 IF (Tcode >= 5) THEN
      !       check days/month when adding months or years only
      dpm = daymon(curdat(1), curdat(2))
      IF (daymon(Datim(1), Datim(2)) == Datim(3)) THEN
         !         stay at end of month regardless of length
         curdat(3) = dpm
      ELSE IF (dpm < curdat(3)) THEN
         !         this month shorter than previous - use end of month
         curdat(3) = dpm
      END IF
   END IF

   IF (Intfg == 0) THEN
      !       convert new time to external format and make it current
      CALL exdate(curdat, Datim)
      IF (Datim(4) == 24) THEN
         !         too many hours
         Datim(4) = 0
         Datim(3) = Datim(3) + 1
         IF (Datim(3) > daymon(Datim(1), Datim(2))) THEN
            !           too many days
            Datim(3) = 1
            Datim(2) = Datim(2) + 1
            IF (Datim(2) > 12) THEN
               !             too many months
               Datim(2) = 1
               Datim(1) = Datim(1) + 1
            END IF
         END IF
      END IF
   ELSE
      !       leave in internal format
      DO i = 1, 5
         Datim(i) = curdat(i)
      END DO
   END IF

END SUBROUTINE spnxdt


SUBROUTINE spckdt(Date1, Date2, Flag)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     determine order of two dates
   !     (adapted from CKDATE)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Date1
   INTEGER, INTENT(IN), DIMENSION(5) :: Date2
   INTEGER, INTENT(INOUT) :: Flag

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - first date
   !     DATE2  - second date
   !     FLAG   - order flag -1: 1<2, 0: 1=2, 1: 1>2

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, idat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check it
   Flag = -99
   i = 0
   Loop_1_1: DO
      i = i + 1
      idat = Date2(i)
      IF (Date1(i) < idat) THEN
         !         first date is sooner
         Flag = -1
      ELSE IF (Date1(i) > idat) THEN
         !         first date is later
         Flag = 1
      ELSE IF (i == 5) THEN
         !         all parts of date are equal
         Flag = 0
      END IF
      IF (Flag/=-99) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE spckdt


SUBROUTINE spwsup(Spivl)
   USE hspf_special_quantity_state, ONLY: nvqd, &
         uvqopx, &
         uvqtyp, &
         uvqpos, &
         uvqlen, &
         ivqpip, &
         uvqpip
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Update user-defined quantities for Global Workspace variables.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Spivl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SPIVL  - interval of run

   !  + + + COMMON BLOCKS + + +
   !     user defined variable quantity definitions

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ptr1, ptr2, uvq

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO uvq = 1, NVqd
      IF (UVqopx(uvq) <= 0) THEN
         !         this is a workspace variable or an internal boolean
         ptr2 = mod(Spivl - 1, UVqlen(uvq)) + UVqpos(uvq)
         IF (UVqopx(uvq)/=0) THEN
            !           internal boolean
            IVqpip(ptr2) = -1
            !           workspace
         ELSE IF (Spivl > 1) THEN
            !             update value from previous interval
            ptr1 = mod(Spivl - 2 + UVqlen(uvq), UVqlen(uvq)) + UVqpos(uvq)
            IF (UVqtyp(uvq) == 2) THEN
               !               integer
               IVqpip(ptr2) = IVqpip(ptr1)
            ELSE
               !               real or dp
               UVqpip(ptr2) = UVqpip(ptr1)
            END IF
         END IF
      END IF
   END DO

END SUBROUTINE spwsup


SUBROUTINE spdist(Messu, Spout, Dsind, Dspos, Rval, Deffrc, Cfrac)
   USE hspf_special_distribution_state, ONLY: &
         spdcnt, &
         spddfg, &
         spdfrc
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle distributed Special Action fractions.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Dsind
   INTEGER, INTENT(IN) :: Dspos
   REAL, INTENT(INOUT) :: Rval
   REAL, INTENT(INOUT) :: Deffrc
   REAL, INTENT(INOUT) :: Cfrac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     SPOUT  - runtime Special Action output level
   !     DSIND  - index of current distribution
   !     DSPOS  - position in current distribution this interval
   !     RVAL   - action value for this interval
   !     DEFFRC - deferred fraction of action value

   !  + + + COMMON BLOCKS + + +
   !     special action distributions

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: mvfrac

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get current fraction
   Cfrac = SPdfrc(Dspos, Dsind)
   !       echo distrib info
   IF (Spout >= 9) WRITE(Messu, *) "use distribut", Dsind, Dspos, Cfrac, Rval

   IF (Deffrc > 0.0) THEN
      !       adjust cfrac if any deferred fraction
      IF (SPddfg(Dsind) == 2) THEN
         !         shift
         mvfrac = Deffrc / (float(SPdcnt(Dsind) - Dspos + 1))
         Cfrac = Cfrac + mvfrac
         Deffrc = Deffrc - mvfrac
      ELSE IF (SPddfg(Dsind) == 3) THEN
         !         accum
         Cfrac = Cfrac + Deffrc
         Deffrc = 0.0
      END IF
   END IF

   !     adjust value
   Rval = Rval * Cfrac
   !       echo new value
   IF (Spout >= 9) WRITE(Messu, *) "adjusted RVAL,CFRAC", Rval, Cfrac

END SUBROUTINE spdist


SUBROUTINE spvqup(Messu, Msgfl, Sclu, Spout, Spivl, Spopno, Addr, Addr2, Accadd, Typcod, Inewvl, &
      Rval, Rnewvl, Rnewv2, Dnewvl, Pipefg)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_special_quantity_state, ONLY: nvqd, &
         uvqopx, &
         uvqadd, &
         uvqtyp, &
         uvqpos, &
         uvqlen, &
         ivqpip, &
         uvqpip, &
         uvqnam
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Update User-defined Variable Quantity pipes after a Special Action

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Spivl
   INTEGER, INTENT(IN) :: Spopno
   INTEGER, INTENT(IN) :: Addr
   INTEGER, INTENT(IN) :: Addr2
   INTEGER, INTENT(IN) :: Accadd
   INTEGER, INTENT(IN) :: Typcod
   INTEGER, INTENT(IN) :: Inewvl
   REAL, INTENT(IN) :: Rval
   REAL, INTENT(IN) :: Rnewvl
   REAL, INTENT(IN) :: Rnewv2
   REAL(KIND=REAL64), INTENT(IN) :: Dnewvl
   INTEGER, INTENT(IN) :: Pipefg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     SPOUT  - runtime Special Action output level
   !     SPIVL  - interval of run
   !     SPOPNO - index of target operation
   !     ADDR   - address of target location
   !     ADDR2  - address of secondary target location
   !     ACCADD - address of accumulator location
   !     TYPCOD - type code: 2=integer, 3=real, 4=double precision
   !     INEWVL - new integer value for pipe
   !     RVAL   - action value for this interval
   !     RNEWVL - new real value for pipe
   !     RNEWV2 - second new real value for pipe
   !     DNEWVL - new double precision value for pipe
   !     PIPEFG - flag indicating whether to fill entire pipe, not just one value

   !  + + + COMMON BLOCKS + + +
   !     user defined variable quantity definitions

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, lcount, n, ptr, sgrp, uvq

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lcount = 0
   !     write (MESSU,*) 'INSIDE SPVQUP'
   !     write (MESSU,*) 'MESSU,SPOUT,SPIVL',MESSU,SPOUT,SPIVL
   !     write (MESSU,*) 'SPOPNO,ADDR,ADDR2,ACCADD',SPOPNO,ADDR,ADDR2,
   !    $                 ACCADD
   !     write (MESSU,*) 'INEWVL,RVAL,RNEWVL,RNEWV2,DNEWVL,PIPEFG',
   !    $                 INEWVL,RVAL,RNEWVL,RNEWV2,DNEWVL,PIPEFG
   DO uvq = 1, NVqd
      IF (((UVqopx(uvq) == Spopno) .OR. (UVqopx(uvq) == 0)) .AND. &
            ((UVqadd(uvq) == Addr) .OR. (UVqadd(uvq) == Addr2) .OR. (UVqadd(uvq) == Accadd))) THEN
         !         update pipe
         !           echo operation and address information
         IF (Spout >= 9) WRITE(Messu, *) "Updating pipe for OPNO", UVqopx(uvq), " for address", &
               UVqadd(uvq)

         IF (UVqtyp(uvq)/=Typcod) THEN
            !           type mismatch between UVQUAN and base variable
            CALL omsti(Typcod)
            CALL omsti(UVqtyp(uvq))
            i = 6
            CALL omstc(i, UVqnam(uvq))
            sgrp = 111
            CALL omsg(Messu, Msgfl, Sclu, sgrp, lcount)
         END IF

         IF (Pipefg == 1) THEN
            !           must fill entire pipe, not just single value
            n = UVqlen(uvq)
            ptr = UVqpos(uvq)
         ELSE
            !           only update last value
            n = 1

            !           compute pointer for current interval
            IF (UVqopx(uvq) == 0) THEN
               !             workspace - look at current interval
               ptr = mod(Spivl - 1, UVqlen(uvq)) + UVqpos(uvq)
            ELSE
               !             current operation - look at previous interval
               ptr = mod(Spivl - 2 + UVqlen(uvq), UVqlen(uvq)) + UVqpos(uvq)
            END IF
         END IF

         !           echo pointer
         IF (Spout >= 9) WRITE(Messu, *) "    update PTR,N", ptr, n

         !         reset value(s) in pipe
         DO i = 1, n
            IF (UVqtyp(uvq) == 2) THEN
               !             integer
               !               echo old and new values
               IF (Spout >= 9) WRITE(Messu, *) "PTR,OLD,NEW", ptr, IVqpip(ptr), Inewvl
               IVqpip(ptr) = Inewvl
            ELSE IF (UVqtyp(uvq) == 3) THEN
               !             real
               IF (UVqadd(uvq) == Addr) THEN
                  !               update first value
                  !                 echo old and new values
                  IF (Spout >= 9) WRITE(Messu, *) "PTR,OLD,NEW", ptr, UVqpip(ptr), Rnewvl
                  UVqpip(ptr) = Rnewvl
               ELSE IF (UVqadd(uvq) == Addr2) THEN
                  !               update second value
                  !                 echo old and new values
                  IF (Spout >= 9) WRITE(Messu, *) "PTR,OLD,NEW", ptr, UVqpip(ptr), Rnewv2
                  UVqpip(ptr) = Rnewv2
               ELSE IF (UVqadd(uvq) == Accadd) THEN
                  !               update accumulator
                  !                 echo old and new values
                  IF (Spout >= 9) WRITE(Messu, *) "PTR,OLD,NEW", ptr, UVqpip(ptr), Rval
                  UVqpip(ptr) = Rval
               END IF
            ELSE IF (UVqtyp(uvq) == 4) THEN
               !             double precision
               IF (UVqadd(uvq) == Addr) THEN
                  !               update first value
                  !                 echo old and new values
                  IF (Spout >= 9) WRITE(Messu, *) "PTR,OLD,NEW", ptr, UVqpip(ptr), sngl(Dnewvl)
                  UVqpip(ptr) = sngl(Dnewvl)
               ELSE IF (UVqadd(uvq) == Accadd) THEN
                  !               update accumulator
                  !                 echo old and new values
                  IF (Spout >= 9) WRITE(Messu, *) "PTR,OLD,NEW", ptr, UVqpip(ptr), Rval
                  UVqpip(ptr) = Rval
               END IF
            END IF
            ptr = ptr + 1
         END DO
      END IF
   END DO

END SUBROUTINE spvqup


SUBROUTINE spsort(Messu, Sortfg, Spafp, Spaknd, Spout)
   USE hspf_special_instruction_state, ONLY: spins, &
         spptr
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     Sort Special Actions after an undated, deferred, or distributed
   !     Action has been re-dated.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Sortfg
   INTEGER, INTENT(IN) :: Spafp
   INTEGER, INTENT(IN) :: Spaknd
   INTEGER, INTENT(IN) :: Spout

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     SORTFG - flag indicating how sort should take place
   !     SPAFP  - current special action instruction record number
   !     SPAKND - last special act. instr. record number for this operation
   !     SPOUT  - runtime Special Action output level

   !  + + + COMMON BLOCKS + + +
   !     special action file in memory

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flag, i, j, last, lspafp, lspptr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, spckdt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Sortfg == 2) THEN
      !       undated - try skipping past all undated before checking dates
      !       go to end and work back until an undated is found
      lspafp = Spaknd + 1
      Loop_1_1: DO
         lspafp = lspafp - 1
         IF ((SPins(20, SPptr(lspafp)) > 0) .OR. (lspafp <= (Spafp + 1))) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !       dated - assume likely to stay near the top
      lspafp = Spafp + 1
   END IF

   !     now find how far down this action goes in the list
   !thj      LAST= SPAKND
   last = Spafp
   Loop_1_2: DO
      CALL spckdt(SPins(1, SPptr(Spafp)), SPins(1, SPptr(lspafp)), flag)
      !         echo swap flag
      IF (Spout >= 9) WRITE(Messu, *) " swap flag", flag
      IF ((flag == 0) .AND. (SPins(22, SPptr(Spafp)) > SPins(22, SPptr(lspafp)))) THEN
         flag = 1
         !           echo swap flag
         IF (Spout >= 9) WRITE(Messu, *) " corrected swap flag", flag
      END IF
      IF (flag > 0) THEN
         !         date after next action or date is same but later in uci
         !         than next action
         last = lspafp
         !           echo swap pointers
         IF (Spout >= 9) WRITE(Messu, *) "  swap instr at", Spafp, lspafp

         !         update sort pointer
         lspafp = lspafp + 1
      END IF
      IF ((flag <= 0) .OR. (lspafp > Spaknd)) THEN

         IF (last > Spafp) THEN
            !       finally, move the actions
            lspptr = SPptr(Spafp)
            DO i = Spafp + 1, last
               SPptr(i - 1) = SPptr(i)
            END DO
            SPptr(last) = lspptr
         END IF

         IF (Spout >= 9) THEN
            !       echo new instruction order
            WRITE(Messu, *) "after sorting"
            DO i = Spafp, Spaknd
               WRITE(Messu, 99001) i, (SPins(j, SPptr(i)), j = 1, LENSPI)
               99001 FORMAT("instr", i6, ":", i5, 4I3, i3, i10, i3, g10.4, a4, a2, 3I3, 2I3, g10.4,&
                     3I5, i10, 4I5)
            END DO
         END IF
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE spsort


SUBROUTINE spnewv(Messu, Spout, Actcod, Typcod, Icurvl, Rcurvl, Rcurv2, Dcurvl, Ival, Rval, &
      Cactva, Cactv2, Inewvl, Rnewvl, Rnewv2, Dnewvl)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute new value for Special Action target and echo
   !     to message file if needed.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Actcod
   INTEGER, INTENT(IN) :: Typcod
   INTEGER, INTENT(IN) :: Icurvl
   REAL, INTENT(IN) :: Rcurvl
   REAL, INTENT(IN) :: Rcurv2
   REAL(KIND=REAL64), INTENT(IN) :: Dcurvl
   INTEGER, INTENT(IN) :: Ival
   REAL, INTENT(IN) :: Rval
   CHARACTER(20), INTENT(IN) :: Cactva
   CHARACTER(20), INTENT(IN) :: Cactv2
   INTEGER, INTENT(INOUT) :: Inewvl
   REAL, INTENT(INOUT) :: Rnewvl
   REAL, INTENT(INOUT) :: Rnewv2
   REAL(KIND=REAL64), INTENT(INOUT) :: Dnewvl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     SPOUT  - runtime Special Action output level
   !     ACTCOD - action code
   !     TYPCOD - type code: 2=integer, 3=real, 4=double precision
   !     ICURVL - integer current value
   !     RCURVL - real current value
   !     RCURV2 - second real current value
   !     DCURVL - double precision current value
   !     IVAL   - integer action value
   !     RVAL   - real action value
   !     CACTVL - variable name and subscripts
   !     CACTV2 - second variable name and subscripts
   !     INEWVL - integer new value
   !     RNEWVL - real new value
   !     RNEWV2 - second real new value
   !     DNEWVL - double precision new value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(3), DIMENSION(22), SAVE :: cactcd
   CHARACTER(4), DIMENSION(3), SAVE :: cmvtp
   INTEGER, SAVE :: decp, rlen, sdig
   REAL, SAVE :: undef

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(13) :: cval1, cval2, cval3
   CHARACTER(1), DIMENSION(13) :: cval11, cval21, cval31
   REAL :: rtot

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(cval1, cval11), (cval2, cval21), (cval3, cval31)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA rlen, sdig, decp/13, 5, -5/
   DATA cmvtp/"MOVT", "MOV1", "MOV2"/
   DATA undef/ -1.0E+30/
   DATA cactcd/" = ", " + ", " - ", " * ", " / ", "MIN", "MAX", "ABS", "INT", " ^ ", "LN ", "LOG", &
         "MOD", "SIN", "COS", "TAN", "COT", "SEC", "CSC", "ASN", "ACS", "ATN"/

   !  + + + EXTERNALS + + +
   EXTERNAL decchx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     write (MESSU,*) 'inside SPNEWV: IVAL,RVAL',IVAL,RVAL
   !     write (MESSU,*) 'inside SPNEWV: TYPCOD,ACTCOD',TYPCOD,ACTCOD

   IF (Spout >= 2) THEN
      !       write current value
      IF (Typcod == 2) THEN
         !         integer type
         WRITE(cval1, 99001) Icurvl
      ELSE IF (Typcod == 3) THEN
         !         real
         CALL decchx(Rcurvl, rlen, sdig, decp, cval11)
      ELSE IF (Typcod == 4) THEN
         !         double prec
         WRITE(cval1, 99002) Dcurvl
      END IF
   END IF

   IF (Actcod == 1) THEN
      !       reset
      IF (Typcod == 2) THEN
         !         integer type
         Inewvl = Ival
         !           prepare echo buffer
         IF (Spout >= 2) WRITE(cval3, 99001) Ival
      ELSE
         IF (Typcod == 3) THEN
            !           real type
            !           write (MESSU,*) '    about to set RNEWVL=RVAL',RNEWVL,RVAL
            Rnewvl = Rval
            !           write (MESSU,*) '    just set RNEWVL=RVAL',RNEWVL,RVAL
         ELSE
            !           dp type
            Dnewvl = dble(Rval)
         END IF
         !           prepare echo buffer
         IF (Spout >= 2) CALL decchx(Rval, rlen, sdig, decp, cval31)
      END IF
      !       details about this action
      IF (Spout >= 2) THEN
         !         echo action
         WRITE(Messu, 99003) Cactva, cval1, cval3
         99003 FORMAT(3X, a20, " ORIG:", a13, "          RESET TO = ", a13)
      END IF
   ELSE IF (Actcod <= 22) THEN
      !       arithmetic operator
      IF (Typcod == 2) THEN
         !         integer type

         !         save increment for output
         !           prepare echo buffer
         IF (Spout >= 2) WRITE(cval2, 99001) Ival
         Inewvl = Icurvl
         IF (Ival/=-999) THEN
            !           value is defined
            IF (Actcod == 2) THEN
               !             add
               Inewvl = Icurvl + Ival
            ELSE IF (Actcod == 3) THEN
               !             subtract
               Inewvl = Icurvl - Ival
            ELSE IF (Actcod == 4) THEN
               !             multiply
               Inewvl = Icurvl * Ival
            ELSE IF (Actcod == 5) THEN
               !             divide
               Inewvl = Icurvl / Ival
            ELSE IF (Actcod == 6) THEN
               !             minimum
               Inewvl = min(Icurvl, Ival)
            ELSE IF (Actcod == 7) THEN
               !             maximum
               Inewvl = max(Icurvl, Ival)
            ELSE IF (Actcod == 8) THEN
               !             absolute value
               Inewvl = abs(Ival)
            ELSE IF (Actcod == 9) THEN
               !             integer truncation
               Inewvl = Ival
            ELSE IF (Actcod == 10) THEN
               !             exponentiation
               Inewvl = int(float(Icurvl)**float(Ival))
            ELSE IF (Actcod == 11) THEN
               !             natural logarithm
               IF (Ival >= 1) THEN
                  !               valid log
                  Inewvl = int(log(float(Ival)))
               ELSE
                  !               undefined
                  Inewvl = -999
               END IF
            ELSE IF (Actcod == 12) THEN
               !             logarithm base ten
               IF (Ival >= 1) THEN
                  !               valid log
                  Inewvl = int(log10(float(Ival)))
               ELSE
                  !               undefined
                  Inewvl = -999
               END IF
            ELSE IF (Actcod == 13) THEN
               !             modulus
               Inewvl = mod(Icurvl, Ival)
            ELSE IF (Actcod == 14) THEN
               !             sine
               Inewvl = int(sin(float(Ival)))
            ELSE IF (Actcod == 15) THEN
               !             cosine
               Inewvl = int(cos(float(Ival)))
            ELSE IF (Actcod == 16) THEN
               !             tangent
               Inewvl = int(tan(float(Ival)))
            ELSE IF (Actcod == 17) THEN
               !             cotangent
               Inewvl = int(1.0 / (tan(float(Ival))))
            ELSE IF (Actcod == 18) THEN
               !             secant
               Inewvl = int(1.0 / (cos(float(Ival))))
            ELSE IF (Actcod == 19) THEN
               !             cosecant
               Inewvl = int(1.0 / (sin(float(Ival))))
            ELSE IF (Actcod == 20) THEN
               !             arcsine
               Inewvl = int(asin(float(Ival)))
            ELSE IF (Actcod == 21) THEN
               !             arccosine
               Inewvl = int(acos(float(Ival)))
            ELSE IF (Actcod == 22) THEN
               !             arctangent
               Inewvl = int(atan(float(Ival)))
            END IF
         END IF
         !           prepare echo buffer
         IF (Spout >= 2) WRITE(cval3, 99001) Inewvl
      ELSE
         !         save increment for output
         !           prepare echo buffer
         IF (Spout >= 2) CALL decchx(Rval, rlen, sdig, decp, cval21)
         IF (Typcod == 3) THEN
            !           real type
            Rnewvl = Rcurvl
            IF (Rval > undef) THEN
               !             value is defined
               IF (Actcod == 2) THEN
                  !               add
                  Rnewvl = Rcurvl + Rval
               ELSE IF (Actcod == 3) THEN
                  !               subtract
                  Rnewvl = Rcurvl - Rval
               ELSE IF (Actcod == 4) THEN
                  !               multiply
                  Rnewvl = Rcurvl * Rval
               ELSE IF (Actcod == 5) THEN
                  !               divide
                  Rnewvl = Rcurvl / Rval
               ELSE IF (Actcod == 6) THEN
                  !               minimum
                  Rnewvl = min(Rcurvl, Rval)
               ELSE IF (Actcod == 7) THEN
                  !               maximum
                  Rnewvl = max(Rcurvl, Rval)
               ELSE IF (Actcod == 8) THEN
                  !               absolute value
                  Rnewvl = abs(Rval)
               ELSE IF (Actcod == 9) THEN
                  !               integer truncation
                  Rnewvl = int(Rval)
               ELSE IF (Actcod == 10) THEN
                  !               exponentiation
                  Rnewvl = Rcurvl**Rval
               ELSE IF (Actcod == 11) THEN
                  !               natural logarithm
                  IF (Rval > 0.0) THEN
                     !                 valid log
                     Rnewvl = log(Rval)
                  ELSE
                     !                 undefined
                     Rnewvl = undef
                  END IF
               ELSE IF (Actcod == 12) THEN
                  !               logarithm base ten
                  IF (Rval > 0.0) THEN
                     !                 valid log
                     Rnewvl = log10(Rval)
                  ELSE
                     !                 undefined
                     Rnewvl = undef
                  END IF
               ELSE IF (Actcod == 13) THEN
                  !               modulus
                  Rnewvl = mod(Rcurvl, Rval)
               ELSE IF (Actcod == 14) THEN
                  !               sine
                  Rnewvl = sin(Rval)
               ELSE IF (Actcod == 15) THEN
                  !               cosine
                  Rnewvl = cos(Rval)
               ELSE IF (Actcod == 16) THEN
                  !               tangent
                  Rnewvl = tan(Rval)
               ELSE IF (Actcod == 17) THEN
                  !               cotangent
                  Rnewvl = 1.0 / (tan(Rval))
               ELSE IF (Actcod == 18) THEN
                  !               secant
                  Rnewvl = 1.0 / (cos(Rval))
               ELSE IF (Actcod == 19) THEN
                  !               cosecant
                  Rnewvl = 1.0 / (sin(Rval))
               ELSE IF (Actcod == 20) THEN
                  !               arcsine
                  Rnewvl = asin(Rval)
               ELSE IF (Actcod == 21) THEN
                  !               arccosine
                  Rnewvl = acos(Rval)
               ELSE IF (Actcod == 22) THEN
                  !               arctangent
                  Rnewvl = atan(Rval)
               END IF
            END IF
            !             prepare echo buffer
            IF (Spout >= 2) CALL decchx(Rnewvl, rlen, sdig, decp, cval31)
         ELSE
            !           dp type
            Dnewvl = Dcurvl
            IF (Rval > undef) THEN
               !             value is defined
               IF (Actcod == 2) THEN
                  !               add
                  Dnewvl = Dcurvl + Rval
               ELSE IF (Actcod == 3) THEN
                  !               subtract
                  Dnewvl = Dcurvl - Rval
               ELSE IF (Actcod == 4) THEN
                  !               multiply
                  Dnewvl = Dcurvl * Rval
               ELSE IF (Actcod == 5) THEN
                  !               divide
                  Dnewvl = Dcurvl / Rval
               ELSE IF (Actcod == 6) THEN
                  !               minimum
                  Dnewvl = min(Dcurvl, dble(Rval))
               ELSE IF (Actcod == 7) THEN
                  !               maximum
                  Dnewvl = max(Dcurvl, dble(Rval))
               ELSE IF (Actcod == 8) THEN
                  !               absolute value
                  Dnewvl = dble(abs(Rval))
               ELSE IF (Actcod == 9) THEN
                  !               integer truncation
                  Dnewvl = dble(int(Rval))
               ELSE IF (Actcod == 10) THEN
                  !               exponentiation
                  Dnewvl = Dcurvl**dble(Rval)
               ELSE IF (Actcod == 11) THEN
                  !               natural logarithm
                  IF (Rval > 0.0) THEN
                     !                 valid log
                     Dnewvl = dble(log(Rval))
                  ELSE
                     !                 undefined
                     Dnewvl = undef
                  END IF
               ELSE IF (Actcod == 12) THEN
                  !               logarithm base ten
                  IF (Rval > 0.0) THEN
                     !                 valid log
                     Dnewvl = dble(log10(Rval))
                  ELSE
                     !                 undefined
                     Dnewvl = undef
                  END IF
               ELSE IF (Actcod == 13) THEN
                  !               modulus
                  Dnewvl = mod(Dcurvl, dble(Rval))
               ELSE IF (Actcod == 14) THEN
                  !               sine
                  Dnewvl = dble(sin(Rval))
               ELSE IF (Actcod == 15) THEN
                  !               cosine
                  Dnewvl = dble(cos(Rval))
               ELSE IF (Actcod == 16) THEN
                  !               tangent
                  Dnewvl = dble(tan(Rval))
               ELSE IF (Actcod == 17) THEN
                  !               cotangent
                  Dnewvl = dble(1.0 / (tan(Rval)))
               ELSE IF (Actcod == 18) THEN
                  !               secant
                  Dnewvl = dble(1.0 / (cos(Rval)))
               ELSE IF (Actcod == 19) THEN
                  !               cosecant
                  Dnewvl = dble(1.0 / (sin(Rval)))
               ELSE IF (Actcod == 20) THEN
                  !               arcsine
                  Dnewvl = dble(asin(Rval))
               ELSE IF (Actcod == 21) THEN
                  !               arccosine
                  Dnewvl = dble(acos(Rval))
               ELSE IF (Actcod == 22) THEN
                  !               arctangent
                  Dnewvl = dble(atan(Rval))
               END IF
            END IF
            !             prepare echo buffer
            IF (Spout >= 2) WRITE(cval3, 99002) Dnewvl
         END IF
      END IF
      !       details about this action
      IF (Spout >= 2) THEN
         !         echo action
         WRITE(Messu, 99004) Cactva, cval1, cactcd(Actcod), cval2, cval3
         99004 FORMAT(3X, a20, " ORIG:", a13, " ", a3, " ", a13, " = ", a13)
      END IF
   ELSE
      !       mix two locations up
      rtot = Rcurvl + Rcurv2
      IF (Actcod == 23) THEN
         !         act on total
         Rnewvl = Rval * rtot
      ELSE IF (Actcod == 24) THEN
         !         act on amount in first loc
         Rnewvl = Rval * Rcurvl
      ELSE IF (Actcod == 25) THEN
         !         act on amount in second loc
         Rnewvl = Rval * Rcurv2
      END IF
      Rnewv2 = rtot - Rnewvl

      IF (Spout >= 2) THEN
         !         write details for first loc
         CALL decchx(Rcurvl, rlen, sdig, decp, cval11)
         CALL decchx(Rnewvl, rlen, sdig, decp, cval21)
         WRITE(Messu, 99005) Cactva, cval1, cmvtp(Actcod - 22), cval2
         99005 FORMAT(3X, a20, " ORIG:", a13, "    ", a4, "  RESET TO = ", a13)
         !         write details for second loc
         CALL decchx(Rcurv2, rlen, sdig, decp, cval11)
         CALL decchx(Rval, rlen, sdig, decp, cval21)
         CALL decchx(Rnewv2, rlen, sdig, decp, cval31)
         WRITE(Messu, 99006) Cactv2, cval1, cval2, cval3
         99006 FORMAT(3X, a20, "      ", a13, "     ", a13, "   ", a13)
      END IF
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(3X, i10)
   99002 FORMAT(1PE13.5)
   !     write (MESSU,*) '  end SPNEWV:RVAL,RNEWVL',RVAL,RNEWVL

END SUBROUTINE spnewv


SUBROUTINE spact(Messu, Msgfl, Sclu, Spivl, Spopno, Spout, Lspptr, Spafp, Sortfg)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_special_distribution_state, ONLY: &
         spdcnt, &
         spdtst, &
         spdtcd, &
         spddfg
   USE hspf_special_instruction_state, ONLY: spins, &
         spptr, &
         spinsr, &
         sphdr, &
         spftr
   USE hspf_scratch_state, ONLY: &
         dppad, &
         ipad, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     Perform a Special Action.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Spivl
   INTEGER, INTENT(IN) :: Spopno
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(INOUT) :: Lspptr
   INTEGER, INTENT(INOUT) :: Spafp
   INTEGER, INTENT(OUT) :: Sortfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     SPIVL  - interval of run
   !     SPOPNO - index of target operation
   !     SPOUT  - runtime Special Action output level
   !     LSPPTR - pointer to current Special Action
   !     SPAFP  - current Special Action instruction record number
   !     SORTFG - flag indicating whether resort is needed

   !  + + + COMMON BLOCKS + + +
   !     special action file in memory
   !     special action distributions

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1, i2

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: accadd, actcod, actuvq, addr, addr2, alldel, condck, dadd, dsind, dspos, ftrnum, &
         ftrptr, hdrnum, hdrptr, i, icurvl, inewvl, ival, logblk, taruvq, typcod, uvtyp
   CHARACTER(20) :: cactv2, cactva
   REAL :: cfrac, deffrc, r, rcurv2, rcurvl, rnewv2, rnewvl, rval
   REAL(KIND=REAL64) :: dcurvl, dnewvl
   INTEGER, DIMENSION(5) :: exdat
   INTEGER, DIMENSION(LENSPI) :: lspac

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(lspac(6), typcod), (lspac(7), addr), (lspac(8), actcod), (lspac(9), rval), &
         (lspac(9), ival), (lspac(14), taruvq), (lspac(15), dsind), (lspac(16), dspos), &
         (lspac(17), deffrc), (lspac(18), logblk), (lspac(19), actuvq), (lspac(20), alldel), &
         (lspac(21), accadd), (lspac(23), hdrptr), (lspac(24), hdrnum), (lspac(25), ftrptr), &
         (lspac(26), ftrnum)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daddr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i2/0, 1, 2/

   !  + + + EXTERNALS + + +
   EXTERNAL exdate, gtquan, spbkck, spckdt, spdist, spnewv, spnxdt, sponam, spvqup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     write (MESSU,*) '************************************'
   !     write (MESSU,*) 'Beginning of SPACT'

   !     make a local copy of current action to use equiv
   DO i = 1, LENSPI
      lspac(i) = SPins(i, Lspptr)
   END DO
   addr2 = 0

   IF (actuvq > 0) THEN
      !       action value is a variable, so fetch current value
      !         echo actuvq
      IF (Spout >= 9) WRITE(Messu, *) "fetching variable action value", actuvq
      CALL gtquan(actuvq, Spivl, Spopno, Spout, Messu, i, r, uvtyp)
      IF (uvtyp == 2) THEN
         !         quantity is integer
         !           echo integer value
         IF (Spout >= 9) WRITE(Messu, *) "value is", i
         IF (typcod == 2) THEN
            !           use integer value
            ival = i
         ELSE
            !           convert integer value to real
            rval = float(i)
         END IF
      ELSE
         !         quantity is real
         !           echo real value
         IF (Spout >= 9) WRITE(Messu, *) "value is", r
         IF (typcod == 2) THEN
            !           convert real value to integer
            ival = int(r)
         ELSE
            !           use real value
            rval = r
         END IF
      END IF
   END IF

   IF (dsind/=0) THEN
      !       a distribution is in use
      CALL spdist(Messu, Spout, dsind, dspos, rval, deffrc, cfrac)
      !       update instruction with new deferred fraction
      SPinsr(17, Lspptr) = deffrc
   END IF

   IF (addr < 0) THEN
      !       get current value from pipes
      CALL gtquan(taruvq, Spivl, Spopno, Spout, Messu, icurvl, rcurvl, uvtyp)
      !         convert real to double
      IF (typcod == 4) dcurvl = dble(rcurvl)
   ELSE
      !       current value from pad
      icurvl = IPad(addr)
      IF (typcod == 3) THEN
         !         real
         IF (icurvl == -999) THEN
            !           current value is undefined - set to zero
            rcurvl = 0.0
         ELSE
            !           current value is good
            rcurvl = PAd(addr)
         END IF
      ELSE IF (typcod == 4) THEN
         !         double prec
         IF (icurvl == -999) THEN
            !           current value is undefined - set to zero
            dcurvl = 0.0
         ELSE
            !           current value is good
            dcurvl = DPpad(daddr(addr))
         END IF
      END IF
   END IF

   !       describe variable being acted on
   IF (Spout >= 2) CALL sponam(lspac(10), lspac(12), lspac(7), lspac(6), cactva)

   IF (logblk == 0) THEN
      !       no conditions to check
      condck = 1
   ELSE
      !       check condition
      CALL spbkck(logblk, Spivl, Spopno, Spout, Messu, condck)
   END IF

   Sortfg = 0

   IF ((Spout >= 4) .AND. (hdrnum >= 1)) THEN
      !       echo headers
      DO i = hdrptr, hdrptr + hdrnum - 1
         WRITE(Messu, 99005) SPhdr(i)
         99005 FORMAT(a80)
      END DO
   END IF

   IF (condck >= 1) THEN
      !       take the special action

      IF (actcod >= 23) THEN
         !         mix two locations up, need next action
         Spafp = Spafp + 1
         Lspptr = SPptr(Spafp)
         addr2 = SPins(7, Lspptr)
         IF (addr2 < 0) THEN
            !           get current value from pipes
            CALL gtquan(SPins(14, Lspptr), Spivl, Spopno, Spout, Messu, i, rcurv2, uvtyp)
         ELSE
            !           get current value from pad
            rcurv2 = PAd(addr2)
         END IF
         CALL sponam(SPins(10, Lspptr), SPins(12, Lspptr), SPins(7, Lspptr), SPins(6, Lspptr), &
               cactv2)
      END IF

      !       compute new value
      !       write (MESSU,*) 'BEFORE SPNEWV'
      !       write (MESSU,*) 'MESSU,SPOUT,ACTCOD,TYPCOD',
      !    $                   MESSU,SPOUT,ACTCOD,TYPCOD
      !       write (MESSU,*) 'IVAL,RVAL',
      !    $                   IVAL,RVAL
      !       write (MESSU,*) 'CACTVA,CACTV2',CACTVA,CACTV2
      CALL spnewv(Messu, Spout, actcod, typcod, icurvl, rcurvl, rcurv2, dcurvl, ival, rval, &
            cactva, cactv2, inewvl, rnewvl, rnewv2, dnewvl)
      !       write (MESSU,*) 'AFTER SPNEWV'
      !       write (MESSU,*) 'INEWVL,RNEWVL,RNEWV2,DNEWVL',
      !    $                   INEWVL,RNEWVL,RNEWV2,DNEWVL

      !       update values in osv and uvquans as necessary

      IF (addr > 0) THEN
         !         update in osv
         IF (typcod == 2) THEN
            !           integer
            IPad(addr) = inewvl
         ELSE IF (typcod == 3) THEN
            !           real
            PAd(addr) = rnewvl
            !             increment accumulator
            IF (accadd > 0) PAd(accadd) = PAd(accadd) + rval
         ELSE IF (typcod == 4) THEN
            !           double precision
            dadd = daddr(addr)
            DPpad(dadd) = dnewvl
            IF (accadd > 0) THEN

               !             increment accumulator
               dadd = daddr(accadd)
               DPpad(dadd) = DPpad(dadd) + dble(rval)
            END IF
         END IF
      END IF
      !         second value in osv
      IF (addr2 > 0) PAd(addr2) = rnewv2

      !       check all osv and workspace uvquans to see if their base
      !       variable was changed
      !       write (MESSU,*) 'BEFORE SPVQUP'
      !       write (MESSU,*) 'MESSU,SPOUT,SPIVL',MESSU,SPOUT,SPIVL
      !       write (MESSU,*) 'SPOPNO,ADDR,ADDR2,ACCADD',SPOPNO,ADDR,ADDR2,
      !    $                   ACCADD
      !       write (MESSU,*) 'INEWVL,RVAL,RNEWVL,RNEWV2,DNEWVL,I0',
      !    $                   INEWVL,RVAL,RNEWVL,RNEWV2,DNEWVL,I0
      CALL spvqup(Messu, Msgfl, Sclu, Spout, Spivl, Spopno, addr, addr2, accadd, typcod, inewvl, &
            rval, rnewvl, rnewv2, dnewvl, i0)

   ELSE IF (condck == 0) THEN
      !       condition not satisfied - action skipped
      IF (Spout >= 5) THEN
         !         echo message for skipped action
         WRITE(Messu, 99001)

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT("    SPECIAL ACTION SKIPPED - CONDITION FALSE ")
      END IF
      IF (actcod >= 23) THEN
         !         must also skip second instruction
         Spafp = Spafp + 1
      ELSE IF (dsind > 0) THEN
         !         action is distributed
         IF (SPddfg(dsind) >= 2) THEN
            !           defer current fraction in distribution
            deffrc = deffrc + cfrac
            SPinsr(17, Lspptr) = deffrc
         END IF
      ELSE IF (alldel < 0) THEN
         !         action is deferred on failure
         i = -alldel
         CALL spnxdt(i2, i, i1, SPins(1, Lspptr))
         IF (Spout >= 2) THEN
            !           echo new date
            WRITE(Messu, 99002)(SPins(i, Lspptr), i = 1, 5)
            99002 FORMAT("    DEFERRING UNTIL", i5, "/", i2, "/", i2, 1X, i2, ":", i2)
         END IF
         Sortfg = 1
      END IF
   ELSE
      !       error in spbkck
      WRITE(*, *) "PROGRAM BUG - ERROR IN SPBKCK"
   END IF

   IF (dsind > 0) THEN
      !       check if done with distribution
      IF (dspos == SPdcnt(dsind)) THEN
         !         all done with current distribution
         !           echo distrib done
         IF (Spout >= 9) WRITE(Messu, *) "done distrib:", dsind, dspos, SPdcnt(dsind), deffrc

         IF (deffrc > 0.0) THEN
            !           notify user of lost fraction
            WRITE(Messu, 99003)(lspac(i), i = 1, 5), dsind, deffrc
            99003 FORMAT("WARNING: ON", i5, 4("/", i2), " USING DISTRIBUTION", i3, &
                  " A FRACTION OF", f8.4, " WAS LOST DUE TO FAILURE OF ", &
                  "LOGICAL CONDITIONS ON THE LAST INTERVAL")
         END IF
      ELSE
         !         more to do fraction in this distribution
         SPins(16, Lspptr) = dspos + 1
         !         increment date to next one, internal format
         CALL spnxdt(SPdtcd(dsind), SPdtst(dsind), i1, SPins(1, Lspptr))
         IF ((condck <= 0) .AND. (SPddfg(dsind) >= 2) .AND. (Spout >= 2)) THEN
            !           write deferral message
            CALL exdate(SPins(1, Lspptr), exdat)
            WRITE(Messu, 99004) deffrc, dsind, exdat
            99004 FORMAT("    DEFERRING A FRACTION OF", f8.4, " FROM DISTRIBUTION", i4, &
                  " UNTIL", i5, "/", i2, "/", i2, 1X, i2, ":", i2)
         END IF
         !           echo next distrib
         IF (Spout >= 9) WRITE(Messu, *) "next distrib:", dsind, SPins(16, Lspptr), &
               (SPins(i, Lspptr), i = 1, 5)
         Sortfg = 1
      END IF
   END IF

   IF ((Spout >= 1) .AND. (ftrnum >= 1)) THEN
      !       echo footers
      DO i = ftrptr, ftrptr + ftrnum - 1
         WRITE(Messu, 99006) SPftr(i)
         99006 FORMAT(a20)
      END DO
   END IF

   !     write (MESSU,*) 'End of SPACT'
   !     write (MESSU,*) '************************************'

END SUBROUTINE spact


SUBROUTINE specl(Coptyp, Puno, Spaknd, Spopno, Datim, Messu, Msgfl, Spivl, Spout, Spnund, Spafp)
   USE hspf_special_instruction_state, ONLY: spwsiv, &
         spins, &
         spptr
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     Perform all Special Actions for current operation for current interval.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(6), INTENT(IN) :: Coptyp
   INTEGER, INTENT(IN) :: Puno
   INTEGER, INTENT(IN) :: Spaknd
   INTEGER, INTENT(IN) :: Spopno
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Spivl
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Spnund
   INTEGER, INTENT(INOUT) :: Spafp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     COPTYP - operation type as character string
   !     PUNO   - operation number
   !     SPAKND - last special act. instr. record number for this operation
   !     SPOPNO - index of target operation
   !     DATIM  - current date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - unit number for file containing error messages
   !     SPIVL  - interval of run
   !     SPOUT  - runtime Special Action output level
   !     SPNUND - number of undated special actions
   !     SPAFP  - current special action instruction record number

   !  + + + COMMON BLOCKS + + +
   !     special action file in memory

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: actcnt, datfg, dlast, doitfg, dpos, dptr, lspafp, lspptr, nunrem, sclu, sortfg, &
         upos, uptr
   INTEGER, DIMENSION(5) :: exdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL exdate, spact, spckdt, spsort, spwsup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 203
   !      write (99,*) "spivl coptyp puno spopno spwsiv",SPIVL,COPTYP,
   !     $              PUNO,SPOPNO,SPWSIV
   IF (Spivl > SPwsiv) THEN
      !       update workspace uvquans if not already done this interval
      CALL spwsup(Spivl)
      SPwsiv = Spivl
      !       write (99,*) "updated workspace at interval",SPWSIV
   END IF

   !     initialize action counter
   actcnt = 0

   !     initialize number of undated actions remaining
   nunrem = Spnund

   !     calculate pointer to last dated action
   dlast = Spaknd - nunrem
   Loop_1_1: DO

      !     loop back here to check next

      IF (Spafp <= dlast) THEN
         !         check to see if next dated action is due this interval
         dptr = SPptr(Spafp)
         CALL spckdt(Datim, SPins(1, dptr), doitfg)
         !         >>>>> change gt to ge in next line and in goto 10 to do
         !         >>>>> special action on the time interval where it occurs
         IF (doitfg > 0) THEN
            !           due this interval
            dpos = SPins(22, dptr)
         ELSE
            !           no dated actions this interval
            dpos = 0
         END IF
      ELSE
         !         no dated actions remaining in run
         dpos = 0
      END IF

      IF (nunrem > 0) THEN
         !         there are undated actions remaining this interval
         uptr = SPptr(Spaknd - nunrem + 1)
         upos = SPins(22, uptr)
      ELSE
         !         no remaining undated actions this interval
         upos = 0
      END IF

      IF (dpos == 0) THEN
         !         no dated actions remaining this interval
         IF (upos == 0) THEN
            !           done for this interval
            datfg = -1
         ELSE
            !           only undated remaining
            datfg = 0
         END IF
         !         dated actions remain
      ELSE IF (upos == 0) THEN
         !           only dated actions left
         datfg = 1
         !           need to check
      ELSE IF (dpos < upos) THEN
         !             do dated next
         datfg = 1
      ELSE
         !             do undated next
         datfg = 0
      END IF

      IF (datfg == -1) THEN
         !         no action to take
         lspptr = 0
      ELSE IF (datfg == 0) THEN
         !         take undated action
         lspptr = uptr
         lspafp = SPptr(lspptr)
      ELSE IF (datfg == 1) THEN
         !         take dated action
         lspptr = dptr
         lspafp = Spafp
      END IF

      IF (lspptr > 0) THEN
         !         do the special action
         actcnt = actcnt + 1

         IF ((Spout >= 1) .AND. (actcnt == 1)) THEN
            !           operation info, date and type of variable being acted on

            !           convert time to external format
            CALL exdate(Datim, exdat)
            WRITE(Messu, 99001) Coptyp, Puno, exdat

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(/, " SPEC-ACT: ", a6, 2X, i3, " AT ", i4, 2("/", i2), i3, ":", i2)
         END IF

         !         perform action
         CALL spact(Messu, Msgfl, sclu, Spivl, Spopno, Spout, lspptr, lspafp, sortfg)

         IF (datfg/=1) THEN
            !           took undated action
            nunrem = nunrem - 1
            !           took dated action
         ELSE IF (sortfg == 0) THEN
            !             set pointer to get next special action
            Spafp = lspafp + 1
         ELSE
            !             date was modified - check for change in order
            Spafp = lspafp
            !               there are later dated special actions to check
            IF (Spafp < dlast) CALL spsort(Messu, sortfg, Spafp, dlast, Spout)
         END IF

      END IF
      !       check to see if need next action also
      IF (.NOT.(((Spafp <= dlast) .AND. (doitfg > 0)) .OR. (nunrem > 0))) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE specl


SUBROUTINE sponam(Vnam, Vsub, Addr, Typcod, Cvname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     build special action variable name string

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(2) :: Vnam
   INTEGER, INTENT(IN), DIMENSION(3) :: Vsub
   INTEGER, INTENT(IN) :: Addr
   INTEGER, INTENT(IN) :: Typcod
   CHARACTER(20), INTENT(OUT) :: Cvname

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(4), SAVE :: cblk
   CHARACTER(4), DIMENSION(4), SAVE :: cvtyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: blank

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + DATA INITIALZATIONS + + +
   DATA cblk/"    "/
   DATA cvtyp/"unkn", "INTG", "REAL", "DBLE"/

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   READ(cblk, 99001) blank

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a4)
   IF (Vnam(1) == blank) THEN
      !       dont know variable name
      WRITE(Cvname, 99002) cvtyp(Typcod), Addr

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(a4, " LOC:", i8)
   ELSE IF (Vsub(1) == 0) THEN
      !       name of variable known and no subscripts
      WRITE(Cvname, 99003) Vnam
   ELSE IF (Vsub(2) == 0 .AND. Vsub(1)/=0) THEN
      !       one subscript
      WRITE(Cvname, 99003) Vnam, Vsub(1)
   ELSE IF (Vsub(3) == 0 .AND. Vsub(2)/=0) THEN
      !       two subscripts
      WRITE(Cvname, 99003) Vnam, Vsub(1), Vsub(2)
   ELSE
      !       three subscripts
      WRITE(Cvname, 99003) Vnam, Vsub
   END IF
   99003 FORMAT(a4, a2, 3I4)

END SUBROUTINE sponam


SUBROUTINE spbkck(Logblk, Spivl, Spopno, Spout, Messu, Condck)
   USE hspf_special_condition_state, ONLY: &
         cndcod, &
         cnduvq, &
         cndlnk, &
         cndlog, &
         cndpop, &
         blkcnt, &
         blkpos, &
         blkchn, &
         chncnd, &
         chnuvq, &
         chnkey, &
         cndval
   USE hspf_special_quantity_state, ONLY: uvqpos, &
         uvqlen, &
         ivqpip, &
         uvqnam
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXSTAK = 100

   !  + + + PURPOSE + + +
   !     Determine whether a conditional special action should be taken.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Logblk
   INTEGER, INTENT(IN) :: Spivl
   INTEGER, INTENT(IN) :: Spopno
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(INOUT) :: Condck

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LOGBLK - index of condition to check
   !     SPIVL  - interval of run
   !     SPOPNO - index of target operation
   !     SPOUT  - runtime Special Action output level
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     CONDCK - flag indicating result of check: 0=fail, 1=pass

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     special action conditions
   !     user defined variable quantity definitions

   !  + + + SAVES + + +
   CHARACTER(2), DIMENSION(6), SAVE :: cmpcod
   CHARACTER(5), DIMENSION(2), SAVE :: ctruth
   INTEGER, SAVE :: decp, i0, rlen, sdig

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chval, curchn, curref, epos, errflg, i, ind, key, lstref, opand1, opand2, operat, &
         pointr, pops, ptr, typfg, uvq
   CHARACTER(1), DIMENSION(132) :: echbu1
   CHARACTER(132) :: echbuf
   INTEGER, DIMENSION(2) :: iquan
   REAL, DIMENSION(2) :: quan
   REAL :: r
   INTEGER, DIMENSION(MXSTAK) :: stack

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(echbuf, echbu1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0/0/
   DATA rlen, sdig, decp/13, 5, -5/
   DATA cmpcod/"= ", "!=", "> ", ">=", "< ", "<="/
   DATA ctruth/"FALSE", "TRUE "/

   !  + + + EXTERNALS + + +
   EXTERNAL decchx, getuci, gtquan, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Condck = 1
   errflg = 0

   IF (Logblk > 0) THEN
      !       check condition

      !       initialize chain pointers
      curref = BLkpos(Logblk)
      lstref = curref + BLkcnt(Logblk) - 1
      Loop_1_3: DO

         !       begin do-until loop on chain references

         !         get current value of chain
         curchn = abs(BLkchn(curref))
         CALL gtquan(CHnuvq(curchn), Spivl, Spopno, Spout, Messu, chval, r, i)
         IF (chval == -1) THEN
            !           must compute value this interval

            !           initialize stack and link pointers
            ind = CHncnd(curchn)
            pointr = 0
            CALL zipi(MXSTAK, i0, stack)
            IF (Spout >= 1) THEN
               !             echo chain
               key = -CHnkey(curchn)
               Loop_2_1: DO
                  CALL getuci(i0, key, echbuf(1:80))
                  epos = 80
                  epos = max(4, lenstr(epos, echbuf))
                  WRITE(echbuf(epos + 1:epos + 10), 99001) CHnkey(curchn)

                  !     + + + OUTPUT FORMATS + + +
                  99001 FORMAT(i10)
                  WRITE(Messu, 99002)(echbu1(i), i = 1, epos + 10)
                  99002 FORMAT(132A1)
                  !                 last line of chain
                  IF (echbuf(epos - 3:epos) == "THEN") key = 0
                  IF (key == 0) EXIT Loop_2_1
               END DO Loop_2_1
            END IF
            Loop_2_2: DO

               !           do-until loop for each link

               !             evaluate comparison and push result

               pointr = pointr + 1
               IF (Spout >= 3) THEN
                  !               initialize echo buffer
                  epos = 11
                  echbuf = " "
               END IF
               IF (pointr <= MXSTAK) THEN
                  !               get quantities - all converted to real
                  DO i = 1, 2
                     uvq = CNduvq(i, ind)
                     IF (uvq > 0) THEN
                        !                   get variable quantity
                        IF (Spout >= 3) THEN
                           !                     echo uvquan names
                           WRITE(echbuf(epos:epos + 6), 99003) UVqnam(uvq)
                           99003 FORMAT(a6, ":")
                        END IF
                        CALL gtquan(uvq, Spivl, Spopno, Spout, Messu, iquan(i), quan(i), typfg)
                        !                     convert integer to real
                        IF (typfg == 2) quan(i) = float(iquan(i))
                     ELSE
                        !                   get constant quantity
                        quan(i) = CNdval(i, ind)
                     END IF
                     IF (Spout >= 3) THEN
                        !                   echo quantity
                        epos = epos + 7
                        CALL decchx(quan(i), rlen, sdig, decp, echbu1(epos))
                        epos = epos + rlen + 4
                     END IF
                  END DO
                  IF (Spout >= 3) THEN
                     !                 echo comparison operator
                     WRITE(echbuf(32:33), 99004) cmpcod(CNdcod(ind))
                     99004 FORMAT(a2)
                  END IF

                  !               compare quantities
                  IF ((CNdcod(ind) == 1) .AND. (quan(1) == quan(2))) THEN
                     !                 equal
                     stack(pointr) = 1
                  ELSE IF ((CNdcod(ind) == 2) .AND. (quan(1)/=quan(2))) THEN
                     !                 not equal
                     stack(pointr) = 1
                  ELSE IF ((CNdcod(ind) == 3) .AND. (quan(1) > quan(2))) THEN
                     !                 greater
                     stack(pointr) = 1
                  ELSE IF ((CNdcod(ind) == 4) .AND. (quan(1) >= quan(2))) THEN
                     !                 greater or equal
                     stack(pointr) = 1
                  ELSE IF ((CNdcod(ind) == 5) .AND. (quan(1) < quan(2))) THEN
                     !                 less
                     stack(pointr) = 1
                  ELSE IF ((CNdcod(ind) == 6) .AND. (quan(1) <= quan(2))) THEN
                     !                 less or equal
                     stack(pointr) = 1
                  END IF
                  IF (Spout >= 3) THEN
                     !                 echo truth value
                     WRITE(Messu, 99005) echbuf(1:56), ctruth(stack(pointr) + 1)
                     99005 FORMAT(a55, a5)
                  END IF
               ELSE
                  !               stack overflow
                  chval = -1
                  errflg = 1
               END IF

               IF (errflg >= 0) THEN
                  !               handle stack

                  IF (CNdlnk(ind) <= 0) THEN
                     !                 end of chain - clear stack
                     pops = (pointr - 1) / 2
                  ELSE
                     !                 user has specified proper number of pops
                     pops = CNdpop(ind)
                  END IF

                  DO i = 1, pops
                     IF (errflg == 1) THEN
                        !                   skip rest of stack pops
                     ELSE IF (pointr < 3) THEN
                        !                   stack underflow
                        chval = -2
                        errflg = 1
                     ELSE
                        !                   pop and evaluate an operator and its operands, and
                        !                   push the result
                        opand1 = stack(pointr)
                        operat = stack(pointr - 1)
                        opand2 = stack(pointr - 2)
                        stack(pointr) = 0
                        stack(pointr - 1) = 0
                        pointr = pointr - 2
                        IF (operat == 1) THEN
                           !                     and
                           stack(pointr) = opand1 * opand2
                        ELSE IF (operat == 2) THEN
                           !                     or
                           stack(pointr) = min((opand1 + opand2), 1)
                        END IF
                     END IF
                  END DO

                  IF ((errflg == 0) .AND. (CNdlnk(ind) > 0)) THEN
                     !                 chain not complete
                     pointr = pointr + 1
                     IF (pointr <= MXSTAK) THEN
                        !                   push next operator
                        stack(pointr) = CNdlog(ind)
                     ELSE
                        !                   stack overflow
                        chval = -1
                        errflg = 1
                     END IF
                  END IF

                  !               update index to point to next link, if necessary
                  ind = CNdlnk(ind)

               END IF

               !           end do-until on links
               IF ((errflg/=0) .OR. (ind <= 0)) THEN

                  IF (errflg == 0) THEN
                     !             no error so far
                     IF (pointr/=1) THEN
                        !               error - program bug - stack not complete
                        chval = -3
                        errflg = 1
                     ELSE
                        !               get result from stack
                        chval = stack(1)
                     END IF
                  END IF

                  IF ((Spout >= 1) .AND. (chval >= 0)) THEN
                     !             echo final truth value
                     WRITE(Messu, 99006) ctruth(chval + 1)
                     99006 FORMAT(10X, "CONDITION IS ", a5)
                  END IF

                  !           store value in internal uvquan
                  ptr = mod(Spivl - 1, UVqlen(CHnuvq(curchn))) + UVqpos(CHnuvq(curchn))
                  IVqpip(ptr) = chval
                  EXIT Loop_2_2
               END IF
            END DO Loop_2_2
         END IF

         IF ((Condck == 1) .AND. (errflg == 0)) THEN
            !           check chain result against desired result
            IF ((BLkchn(curref) > 0) .AND. (chval == 1)) THEN
               !             need true - got true
               Condck = 1
            ELSE IF ((BLkchn(curref) < 0) .AND. (chval == 0)) THEN
               !             need false - got false
               Condck = 1
            ELSE
               !             condition fails
               Condck = 0
            END IF
            !         ELSE
            !           block is already false - continue checking only to force
            !           evaluation of last chain if necessary
         END IF

         !         update pointer
         curref = curref + 1
         !       end do-until loop on chains
         IF ((errflg/=0) .OR. (curref > lstref)) EXIT Loop_1_3
      END DO Loop_1_3

   END IF

END SUBROUTINE spbkck


SUBROUTINE mkquan(Messu, Msgfl, Sclu, Mxspv1, Uvqnm1, Nvqd, Typcod, Spout, Quan, Errflg, Ecount, &
      Ival, Rval, Uvqidx)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine if a quantity is constant or a variable and return
   !     the value or a pointer as applicable.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Mxspv1
   CHARACTER(1), INTENT(IN), DIMENSION(Mxspv1) :: Uvqnm1
   INTEGER, INTENT(IN) :: Nvqd
   INTEGER, INTENT(IN) :: Typcod
   INTEGER, INTENT(IN) :: Spout
   CHARACTER(10), INTENT(INOUT) :: Quan
   INTEGER, INTENT(INOUT) :: Errflg
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Ival
   REAL, INTENT(OUT) :: Rval
   INTEGER, INTENT(INOUT) :: Uvqidx

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     MXSPV1 - maximum number of characters in variable quantity names
   !     UVQNM1 - library of variable quantity names
   !     NVQD   - number of active variable quantity names
   !     TYPCOD - type code: 2=integer, 3=real, 4=double precision
   !     SPOUT  - Special Action output level
   !     QUAN   - String containing either a real number or the name of
   !              a user-defined variable quantity
   !     ERRFLG - error flag
   !     ECOUNT - error count
   !     IVAL   - integer value in QUAN, or left unaltered
   !     RVAL   - real value in QUAN, or left unaltered
   !     UVQIDX - index of UVQUAN name, or 0 if invalid, or unaltered

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i10, i6

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, sgrp
   CHARACTER(6) :: lname
   CHARACTER(1), DIMENSION(6) :: name1
   REAL :: r

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(lname, name1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i6, i10/6, 10/

   !  + + + EXTERNALS + + +
   EXTERNAL lftstr, omsg, omstc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Uvqidx = 0

   !     write (MESSU,*) '   in MKQUAN:SPOUT',SPOUT
   IF (Spout >= 10) THEN
      !       echo quantity string
      WRITE(Messu, "(A6,1X,I10)") "ERRFLG", Errflg
      WRITE(Messu, "(A6,1X,I10)") "TYPCOD", Typcod
      WRITE(Messu, "(A6,1X,A1,A10,A1)") "QUAN  ", "|", Quan, "|"
   END IF

   IF (Errflg == 0) THEN
      !       try to read as a number
      CALL lftstr(i10, Quan)
      !         echo quantity string
      IF (Spout >= 10) WRITE(Messu, "(A6,1X,A1,A10,A1)") "QUAN  ", "|", Quan, "|"
      IF (Typcod == 2) THEN
         !         read as integer
         READ(Quan, 99001, ERR=50) i

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(i10)
         Ival = i
         !         WRITE (MESSU,'(A6,1X,I10)') 'IVAL  ',IVAL
      ELSE
         !         read as real
         READ(Quan, 99002, ERR=50) r
         99002 FORMAT(f10.0)
         Rval = r
         !         WRITE (MESSU,'(A6,1X,G10.3)') 'RVAL  ',RVAL
      END IF
      RETURN
      !         assume quan contains a user-defined name
      50 IF (Nvqd > 0) THEN
         !           compare against list of names
         lname = Quan(1:6)
         !           WRITE (MESSU,'(A6,1X,A1,A6,A1)') 'LNAME ','|',LNAME,'|'
         Uvqidx = chkstr(i6, Nvqd, name1, Uvqnm1)
         !           WRITE (MESSU,'(A6,1X,I10)') 'UVQIDX',UVQIDX
      END IF
      IF (Uvqidx == 0) THEN
         !           invalid user-defined name given
         Errflg = 1
         CALL omstc(i10, Quan)
         sgrp = 7
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      END IF
   END IF

END SUBROUTINE mkquan


SUBROUTINE upquan(Spivl, Spopno)
   USE hspf_special_quantity_state, ONLY: nvqd, &
         uvqopx, &
         uvqadd, &
         uvqtyp, &
         uvqpos, &
         uvqlen, &
         ivqpip, &
         uvqpip
   USE hspf_scratch_state, ONLY: &
         dppad, &
         ipad, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Update all pipes for user-defined variable quantities based
   !     on variables in an operation.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Spivl
   INTEGER, INTENT(IN) :: Spopno

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SPOPNO - index of target operation
   !     SPIVL  - interval of run

   !  + + + COMMON BLOCKS + + +
   !     user defined variable quantity definitions

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ptr, uvq

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daddr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO uvq = 1, NVqd
      IF (UVqopx(uvq) == Spopno) THEN
         !         condition depends on this operation

         !         compute pointer for current interval
         ptr = mod(Spivl - 1, UVqlen(uvq)) + UVqpos(uvq)

         !         update pipe
         IF (UVqtyp(uvq) == 2) THEN
            !           integer
            IVqpip(ptr) = IPad(UVqadd(uvq))
         ELSE IF (UVqtyp(uvq) == 3) THEN
            !           real
            UVqpip(ptr) = PAd(UVqadd(uvq))
         ELSE IF (UVqtyp(uvq) == 4) THEN
            !           double precision
            UVqpip(ptr) = sngl(DPpad(daddr(UVqadd(uvq))))
         END IF

      END IF
   END DO

END SUBROUTINE upquan


SUBROUTINE gtquan(Uvq, Spivl, Spopno, Spout, Messu, Ival, Rval, Typfg)
   USE hspf_special_quantity_state, ONLY: uvqopx, &
         uvqtyp, &
         uvqlag, &
         uvqagg, &
         uvqafg, &
         uvqpos, &
         uvqlen, &
         ivqpip, &
         uvqmul, &
         uvqpip
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate a user-defined variable quantity

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Uvq
   INTEGER, INTENT(IN) :: Spivl
   INTEGER, INTENT(IN) :: Spopno
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(INOUT) :: Ival
   REAL, INTENT(INOUT) :: Rval
   INTEGER, INTENT(OUT) :: Typfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UVQ    - index of quantity to calculate, if negative, then get
   !            - value of workspace slot
   !     SPIVL  - interval of run
   !     SPOPNO - index of target operation
   !     SPOUT  - runtime Special Action output level
   !     MESSU  - unit number to write messages on
   !     IVAL   - integer value of quantity, or left unaltered
   !     RVAL   - real value of quantity, or left unaltered
   !     TYPFG  - type of quantity: 2=integer, 3=real

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, SAVE :: undef

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: current, endpip, first, last, luvq, ptr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA undef/ -1.0E+30/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   luvq = abs(Uvq)

   !     determine first and last values to accumulate

   !     find current interval in pipe
   current = mod(Spivl - 1, UVqlen(luvq)) + UVqpos(luvq)

   !       quantity is downstream - point back one interval to get last update
   IF (Spopno <= UVqopx(luvq)) current = current - 1

   IF (Uvq < 0) THEN
      !       just get current value
      last = current
   ELSE
      !       step back intervals for lag
      last = current - UVqlag(Uvq)
   END IF

   !     make sure pointer is within range of pipe
   !       wrap around
   IF (last < UVqpos(luvq)) last = last + UVqlen(luvq)
   IF (Spout >= 10) THEN
      WRITE(Messu, *) " GTQUAN UVQLEN,POS,LAG", UVqlen(luvq), UVqpos(luvq), UVqlag(luvq)
      WRITE(Messu, *) " GTQUAN CURRENT,LAST,UVQ,LUVQ", current, last, Uvq, luvq
      IF (luvq == 119) THEN
         WRITE(Messu, *) "GTQUAN UVQPIP(119)", UVqpip(119)
      ELSE IF (luvq == 142) THEN
         WRITE(Messu, *) "GTQUAN UVQPIP(142)", UVqpip(142)
      END IF
   END IF

   IF (Uvq >= 0) THEN
      !       finish setting up and retrieving overall value

      !       count back for multiple intervals to aggregate
      first = last - UVqagg(Uvq) + 1

      !       make sure pointer is within range of pipe
      !         wrap around
      IF (first < UVqpos(Uvq)) first = first + UVqlen(Uvq)

      !       initialize values
      IF (UVqafg(Uvq) == 3) THEN
         !         maximum
         Ival = -1000000
         Rval = -1.0E+30
      ELSE IF (UVqafg(Uvq) == 4) THEN
         !         minimum
         Ival = 1000000
         Rval = 1.0E+30
      ELSE
         !         sum or average
         Ival = 0
         Rval = 0.0
      END IF

      !       initialize pointer
      ptr = first - 1
      endpip = UVqpos(Uvq) + UVqlen(Uvq) - 1
      Loop_1_1: DO

         !       accumulate values

         !         update pointer
         ptr = ptr + 1
         !           reset to beginning
         IF (ptr > endpip) ptr = UVqpos(Uvq)

         IF (UVqtyp(Uvq) == 2) THEN
            !           integer
            Typfg = 2
            IF (Ival/=-999) THEN
               !             aggregated value is still defined
               IF (UVqafg(Uvq) == 3) THEN
                  !               max
                  Ival = max(Ival, IVqpip(ptr))
               ELSE IF (UVqafg(Uvq) == 4) THEN
                  !               min
                  Ival = min(Ival, IVqpip(ptr))
               ELSE IF (IVqpip(ptr) == -999) THEN
                  !               new value is undefined - make sum undefined
                  Ival = -999
               ELSE IF (UVqafg(Uvq) == 1) THEN
                  !               sum
                  Ival = Ival + IVqpip(ptr)
               END IF
            END IF
         ELSE
            !           real or double precision
            Typfg = 3
            IF (Rval/=undef) THEN
               !             aggregated value is still defined
               IF (UVqafg(Uvq) == 3) THEN
                  !               max
                  Rval = max(Rval, UVqpip(ptr))
               ELSE IF (UVqafg(Uvq) == 4) THEN
                  !               min
                  Rval = min(Rval, UVqpip(ptr))
               ELSE IF (UVqpip(ptr) == undef) THEN
                  !               new value is undefined - make sum or aver undefined
                  Rval = undef
               ELSE IF (UVqafg(Uvq) == 1) THEN
                  !               sum
                  Rval = Rval + UVqpip(ptr)
               ELSE IF (UVqafg(Uvq) == 2) THEN
                  !               aver
                  Rval = Rval + UVqpip(ptr) / float(UVqagg(Uvq))
               END IF
            END IF
         END IF

         IF (ptr == last) THEN

            IF (UVqtyp(Uvq) == 2) THEN
               !         integer
               !           defined value
               IF (Ival/=-999) Ival = int(float(Ival) * UVqmul(Uvq))
               !         real
            ELSE IF (Rval/=undef) THEN
               !           defined value
               Rval = Rval * UVqmul(Uvq)
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
      !       go ahead and get value
   ELSE IF (UVqtyp(luvq) == 2) THEN
      !         integer
      Ival = IVqpip(last)
      Rval = 0.0
      Typfg = 2
   ELSE
      !         real
      Rval = UVqpip(last)
      Ival = 0
      Typfg = 3
   END IF

END SUBROUTINE gtquan


FUNCTION daddr(Iaddr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the DPPAD address from the PAD address.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iaddr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IADDR  - address in PAD/IPAD array of a variable - must be odd

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   INTEGER :: daddr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   daddr = (Iaddr - 1) / 2 + 1

END FUNCTION daddr


SUBROUTINE ckrwid(Uvqopx, Uvqlag, Optyp, Topfst, Toplst, Maxopn, Opntab, Nopns, Runwid)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Checks the target operations of a special action to
   !     determine any restriction in run width caused by
   !     user-defined variable quantities.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Uvqopx
   INTEGER, INTENT(IN) :: Uvqlag
   CHARACTER(6), INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Topfst
   INTEGER, INTENT(IN) :: Toplst
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(IN) :: Nopns
   INTEGER, INTENT(INOUT) :: Runwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UVQOPX - operation index of base variable for user-defined
   !              variable quantity
   !     UVQLAG - lag in intervals for user-defined variable quantity
   !     OPTYP  - operation type of special action target(s)
   !     TOPFST - first target operation ID number of special action target(s)
   !     TOPLST - last target operation ID number of special action target(s)
   !     MAXOPN - maximum number of operations
   !     OPNTAB - information on operations
   !     NOPNS  - number of operations
   !     RUNWID - maximum run span width allowed by user-defined variable
   !              quantities - 0 if no restrictions

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rstric, start, topx

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     do-until checked all target ops
   start = 1
   Loop_1_1: DO
      topx = opnno(Optyp, Topfst, Toplst, Maxopn, Opntab, start, Nopns)
      IF (topx > 0) THEN
         !         check this operation
         IF (topx < Uvqopx) THEN
            !           quantity is downstream of target - can run lag+1 ivls
            rstric = Uvqlag + 1
            IF (Runwid <= 0) THEN
               !             this is first restriction
               Runwid = rstric
            ELSE
               !             lowest restriction applies
               Runwid = min(Runwid, rstric)
            END IF
         ELSE IF (topx > Uvqopx) THEN
            !           quantity is upstream of target
            !             run width is determined later in pspips
            !             set flag value
            IF (Runwid == 0) Runwid = -1
            !           quantity is in same operation as target
            !           no run width restriction
         END IF
      END IF

      !       increment operation pointer
      start = start + 1

      !     end of loop on target operations
      IF (topx <= 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE ckrwid


SUBROUTINE sparse(Spout, Stline, Outlev, Messu, Msgfl, Sclu, Ecount, Ucibuf, Key, Newchn, Numlin)
   USE hspf_special_condition_state, ONLY: ncond, &
         cndcod, &
         cnduvq, &
         cndlnk, &
         cndlog, &
         cndpop, &
         cndval
   USE hspf_special_quantity_state, ONLY: mxspvq, &
         nvqd, &
         uvqnm1
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXITEM = 200

   !  + + + PURPOSE + + +
   !     Parse free-form special action line(s) into a logic chain.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Stline
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(INOUT) :: Ecount
   CHARACTER(80), INTENT(INOUT) :: Ucibuf
   INTEGER, INTENT(INOUT) :: Key
   INTEGER, INTENT(OUT) :: Newchn
   INTEGER, INTENT(INOUT) :: Numlin

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SPOUT  - runtime Special Action output level
   !     STLINE - position of beginning of line after any keywords
   !     OUTLEV - run interpreter output level
   !     MESSU  - unit number to write messages on
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     ECOUNT - error count
   !     UCIBUF - buffer containing current record from uci file
   !     KEY    - current record number in uci file
   !     NEWCHN - pointer to beginning of new condition chain
   !     NUMLIN - number of UCI lines in chain specification

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     special action conditions
   !     user defined variable quantity definitions

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(3), SAVE :: clogop
   INTEGER, SAVE :: decp, i0, i3, rlen, sdig
   CHARACTER(1), SAVE :: space

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: buflen, curlev, donefg, echpos, errflg, i, j, lpars, max, nitem, pos, precon, &
         prepos, rpars, sgrp
   CHARACTER(10) :: citem
   CHARACTER(80) :: echbuf
   INTEGER, DIMENSION(MXITEM) :: itmtyp, parlev

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: cknblv, lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i3/0, 3/
   DATA rlen, sdig, decp/10, 5, -5/
   DATA space/" "/
   DATA clogop/"AND ", "OR  ", "THEN"/

   !  + + + EXTERNALS + + +
   EXTERNAL decchx, getuci, mkquan, omsg, omstc, omsti, spitem, zipc, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize variables
   Numlin = 1
   precon = NCond
   nitem = 0
   CALL zipi(MXITEM, nitem, parlev)
   CALL zipi(MXITEM, nitem, itmtyp)
   pos = Stline
   curlev = 0
   donefg = 0
   i = 80
   buflen = lenstr(i, Ucibuf)
   rpars = 0
   lpars = 0
   CALL zipc(i, space, echbuf)

   !     begin do-until loop on items

   100 IF (pos <= buflen) THEN
      !         more to do on this line

      !         get next item
      nitem = nitem + 1
      prepos = pos
      CALL spitem(Ucibuf, buflen, pos, citem, itmtyp(nitem))
      !         process item by code
      SELECT CASE (itmtyp(nitem))
      CASE (1)
         GOTO 150
      CASE (2)
         GOTO 150
      CASE (3)
         GOTO 150
      CASE (4)
         GOTO 200
      CASE (5)
         GOTO 200
      CASE (6)
         GOTO 200
      CASE (7)

         !         quantity
         IF (nitem == 1) THEN
            !             left operand at beginning of line
            i = 1
            NCond = NCond + 1
            CNdpop(NCond) = 0
         ELSE IF ((itmtyp(nitem - 1) >= 1) .AND. (itmtyp(nitem - 1) <= 3)) THEN
            !             left operand after left parenthesis
            i = 1
            NCond = NCond + 1
            CNdpop(NCond) = 0
         ELSE IF ((itmtyp(nitem - 1) == 9) .OR. (itmtyp(nitem - 1) == 10)) THEN
            !             left operand after logical operator
            i = 1
            NCond = NCond + 1
            CNdpop(NCond) = 0
         ELSE IF (itmtyp(nitem - 1) == 8) THEN
            !             right operand after comparison operator
            i = 2
         ELSE
            !             error - quantity not in proper position
            CALL omsti(prepos)
            i = 10
            CALL omstc(i, citem(1:10))
            sgrp = 84
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            donefg = -1
         END IF
         IF (donefg == 0) THEN
            !             get quantity
            errflg = 0
            max = MXSPVQ * 6
            !             write (MESSU,*) 'Before MKQUAN for CNDUVQ:SPOUT',SPOUT
            CALL mkquan(Messu, Msgfl, Sclu, max, UVqnm1, NVqd, i3, Spout, citem, errflg, Ecount, &
                  j, CNdval(i, NCond), CNduvq(i, NCond))
            !               error occurred reading a quantity
            IF (errflg/=0) donefg = -1
            IF ((donefg == 0) .AND. (Outlev > 2)) THEN
               !               prepare echo buffer
               IF (i == 1) THEN
                  !                 first quantity
                  echpos = 11
               ELSE
                  !                 second quantity
                  echpos = 25
               END IF
               IF (CNduvq(i, NCond) > 0) THEN
                  !                 variable quantity
                  WRITE(echbuf(echpos:echpos + 9), 99001) citem(1:6)

                  !     + + + OUTPUT FORMATS + + +
                  99001 FORMAT(a6)
               ELSE
                  !                 constant quantity
                  CALL decchx(CNdval(i, NCond), rlen, sdig, decp, echbuf(echpos:echpos + 9))
               END IF
            END IF
         END IF
         GOTO 300
      CASE (8)

         !         comparison operator
         IF (nitem == 1) THEN
            !             too early
            donefg = -1
         ELSE IF (itmtyp(nitem - 1)/=7) THEN
            !             previous item is not a quantity
            donefg = -1
         ELSE IF (nitem > 2) THEN
            !             check before previous item - must be a logical operator or
            !             a left parenthesis
            !               previous quantity is not a left operand
            IF ((itmtyp(nitem - 2)/=9) .AND. (itmtyp(nitem - 2)/=10) .AND. (itmtyp(nitem - 2) >= 4)&
                  ) THEN
               donefg = -1
            END IF
         END IF
         IF (donefg/=0) THEN
            !             error - comparison operator not in proper position
            CALL omsti(prepos)
            i = 2
            CALL omstc(i, citem(1:2))
            sgrp = 85
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         ELSE
            !             process comparison operator
            IF (citem(1:3) == "!= ") THEN
               !               not equal
               CNdcod(NCond) = 2
            ELSE IF (citem(1:3) == ">= ") THEN
               !               greater or equal
               CNdcod(NCond) = 4
            ELSE IF (citem(1:3) == "<= ") THEN
               !               less or equal
               CNdcod(NCond) = 6
            ELSE IF (citem(1:2) == "= ") THEN
               !               equal
               CNdcod(NCond) = 1
            ELSE IF (citem(1:2) == "> ") THEN
               !               greater
               CNdcod(NCond) = 3
            ELSE IF (citem(1:2) == "< ") THEN
               !               less
               CNdcod(NCond) = 5
            ELSE
               !               error - unrecognized comparison code
               CALL omsti(prepos)
               i = 10
               CALL omstc(i, citem(1:10))
               sgrp = 86
               CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
               donefg = -1
            END IF
            IF ((donefg == 0) .AND. (Outlev > 2)) THEN
               !               prepare echo buffer
               WRITE(echbuf(22:23), 99002) citem(1:2)
               99002 FORMAT(a2)
            END IF
         END IF
         GOTO 300
      CASE (9)
         GOTO 250
      CASE (10)
         GOTO 250
      CASE (11)

         !         delimiter found
         IF (nitem < 4) THEN
            !             too early
            donefg = -1
         ELSE IF (((itmtyp(nitem - 1)/=7) .OR. (itmtyp(nitem - 2)/=8)) .AND. &
                  ((itmtyp(nitem - 1) < 4) .OR. (itmtyp(nitem - 1) > 6))) THEN
            !             does not follow either a right parenthesis or a
            !             compop-quantity sequence
            donefg = -1
         END IF
         IF (donefg/=0) THEN
            !             error - THEN not in proper position
            CALL omsti(prepos)
            sgrp = 88
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         ELSE IF (curlev/=0) THEN
            !             error - not enough right parentheses
            sgrp = 89
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            donefg = -1
         END IF
         IF (donefg == 0) THEN
            !             done - last link pointer is null
            donefg = 1
            CNdlnk(NCond) = 0
            IF (Outlev > 2) THEN
               !               write output buffer
               WRITE(echbuf(41:44), 99003) clogop(3)
               WRITE(echbuf(6:8), 99004) lpars
               WRITE(echbuf(9:9), 99005)
               WRITE(echbuf(37:39), 99004) rpars
               WRITE(echbuf(36:36), 99006)
               WRITE(Messu, 99007) echbuf
               lpars = 0
               rpars = 0
               echbuf = " "
            END IF
         END IF
         GOTO 300
      END SELECT

      !           error - program bug
      WRITE(*, *) "ERROR PARSING LINE", Key, " AT POS", prepos
      GOTO 300

      !         left parenthesis
      150 IF (nitem > 1) THEN
         !             make sure previous item was a logic operator or a
         !             left parenthesis
         IF ((itmtyp(nitem - 1)/=9) .AND. (itmtyp(nitem - 1)/=10)) THEN
            !               previous item was not a logic operator
            IF ((itmtyp(nitem - 1) < 1) .OR. (itmtyp(nitem - 1) > 3)) THEN
               !                 error - left parenthesis in improper position
               CALL omsti(prepos)
               sgrp = 80
               CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
               donefg = -1
            END IF
         END IF
      END IF
      IF (donefg == 0) THEN
         !             proper position
         curlev = curlev + 1
         parlev(nitem) = curlev
         lpars = lpars + 1
      END IF
      GOTO 300

      !         right parenthesis
      200 IF (nitem < 3) THEN
         !             too early
         donefg = -1
      ELSE IF ((itmtyp(nitem - 1)/=7) .OR. (itmtyp(nitem - 2)/=8)) THEN
         !             right paren doesn't follow a compop-quantity sequence
         !               right paren doesn't follow another right paren
         IF ((itmtyp(nitem - 1) < 4) .OR. (itmtyp(nitem - 1) > 6)) donefg = -1
      END IF
      IF (donefg == -1) THEN
         !             error - right parenthesis in improper position
         CALL omsti(prepos)
         sgrp = 81
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         !             proper position
      ELSE IF (curlev < 1) THEN
         !               error - too many right parentheses
         CALL omsti(prepos)
         sgrp = 82
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         donefg = -1
      ELSE
         !               calculate number of logic stack pops
         i = nitem - 1
         Loop_1_1: DO
            IF ((itmtyp(i) == 9) .OR. (itmtyp(i) == 10)) THEN
               !                   intervening logical operator
               !                     this operator to be popped from this parenthesis
               IF (parlev(i) <= curlev) CNdpop(NCond) = CNdpop(NCond) + 1
            ELSE IF ((itmtyp(i) >= 1) .AND. (itmtyp(i) <= 3)) THEN
               !                   found a left parenthesis
               IF (parlev(i) == curlev) THEN
                  !                     found matching left parenthesis
                  IF (itmtyp(i) == (itmtyp(nitem) - 3)) THEN
                     !                       type of parenthesis matches
                     parlev(nitem) = curlev
                     i = -1
                  ELSE
                     !                       error - right parenthesis doesn't match left
                     CALL omsti(prepos)
                     sgrp = 83
                     CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
                     donefg = -1
                  END IF
               END IF
            END IF
            i = i - 1
            IF ((i <= 0) .OR. (donefg/=0)) THEN

               IF (donefg >= 0) THEN
                  !                 proper right parenthesis
                  rpars = rpars + 1
                  curlev = curlev - 1
               END IF
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1

      END IF
      GOTO 300

      !         logical operator
      250 IF (nitem < 4) THEN
         !             too early
         donefg = -1
      ELSE IF (((itmtyp(nitem - 1)/=7) .OR. (itmtyp(nitem - 2)/=8)) .AND. &
               ((itmtyp(nitem - 1) < 4) .OR. (itmtyp(nitem - 1) > 6))) THEN
         !             does not follow either a right parenthesis or a
         !             compop-quantity sequence
         donefg = -1
      END IF
      IF (donefg/=0) THEN
         !             error - logical operator not in proper position
         CALL omsti(prepos)
         i = 3
         CALL omstc(i, citem(1:3))
         sgrp = 87
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      ELSE
         !             process logic operator
         CNdlog(NCond) = itmtyp(nitem) - 8
         CNdlnk(NCond) = NCond + 1
         parlev(nitem) = curlev
         IF (Outlev > 2) THEN
            !               write output buffer
            WRITE(echbuf(41:44), 99003) clogop(CNdlog(NCond))
            WRITE(echbuf(6:8), 99004) lpars
            WRITE(echbuf(9:9), 99005)
            WRITE(echbuf(37:39), 99004) rpars
            WRITE(echbuf(36:36), 99006)
            WRITE(Messu, 99007) echbuf
            lpars = 0
            rpars = 0
            echbuf = " "
         END IF
      END IF

      !         end computed goto
   ELSE
      !         end of line - need to read new line
      CALL getuci(i0, Key, Ucibuf)
      i = 80
      buflen = lenstr(i, Ucibuf)
      pos = cknblv(i, Ucibuf)
      Numlin = Numlin + 1
   END IF
   !     end of do-until loop on items
   300 IF (donefg == 0) GOTO 100

   IF (donefg < 0) THEN
      !       an error ocurred - omit new chain
      NCond = precon
      Newchn = 0
   ELSE
      !       chain is valid
      Newchn = precon + 1
   END IF
   99003 FORMAT(a4)
   99004 FORMAT(i3)
   99005 FORMAT("(")
   99006 FORMAT(")")
   99007 FORMAT(a80)

END SUBROUTINE sparse


SUBROUTINE spitem(Ucibuf, Buflen, Bufpos, Citem, Itmtyp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read next item from a line in buffer, and return a type code.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Buflen
   INTEGER, INTENT(INOUT) :: Bufpos
   CHARACTER(10), INTENT(INOUT) :: Citem
   INTEGER, INTENT(INOUT) :: Itmtyp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIBUF - buffer containing current record from uci file
   !     BUFLEN - actual length of buffer, excluding trailing blanks
   !     BUFPOS - starting position of next item in buffer
   !     CITEM  - character variable for next item
   !     ITMTYP - item type code:
   !               1  (
   !               2  [
   !               3  {
   !               4  )
   !               5  ]
   !               6  }
   !               7  quantity, either number or user-defined quantity name
   !               8  comparison operator: =, !=, >, <, >=, <=
   !               9  logical operator AND
   !              10  logical operator OR
   !              11  delimiter: THEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: compop
   CHARACTER(1), DIMENSION(6), SAVE :: paren
   CHARACTER(1), SAVE :: space

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: charfg, donefg, endfg, i, itpos

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA paren/"(", "[", "{", ")", "]", "}"/
   DATA compop/"=", "/", "<", ">"/
   DATA space/" "/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize
   donefg = 0
   endfg = 0
   charfg = 0
   Itmtyp = 0
   itpos = 1
   Citem = "          "

   !     check for parenthesis
   i = 0
   Loop_1_4: DO
      i = i + 1
      IF (Ucibuf(Bufpos:Bufpos) == paren(i)) THEN
         !         found parenthesis
         Itmtyp = i
         Citem(itpos:itpos) = paren(i)
         endfg = 1
         Bufpos = Bufpos + 1
      END IF
      IF ((i >= 6) .OR. (endfg/=0)) THEN

         IF (endfg == 0) THEN
            !       check for comparison operator
            i = 0
            Loop_2_1: DO
               i = i + 1
               IF (Ucibuf(Bufpos:Bufpos) == compop(i)) THEN
                  !           found comparison operator
                  Itmtyp = 8
                  Citem(itpos:itpos) = compop(i)
                  Bufpos = Bufpos + 1
                  itpos = itpos + 1
               END IF
               IF ((i >= 4) .OR. (Itmtyp/=0)) EXIT Loop_2_1
            END DO Loop_2_1
         END IF
         DO

            !     loop until find end of item (and trailing spaces if any)

            IF (endfg/=1) THEN
               !         process next character

               !         check for space
               IF (Ucibuf(Bufpos:Bufpos) == space) THEN
                  !           found end of item
                  endfg = 1
                  Bufpos = Bufpos + 1
               END IF

               IF ((endfg == 0) .AND. (donefg == 0)) THEN
                  !           check for parenthesis
                  i = 0
                  Loop_3_2: DO
                     i = i + 1
                     !               found parenthesis
                     IF (Ucibuf(Bufpos:Bufpos) == paren(i)) donefg = 1
                     IF ((i >= 6) .OR. (donefg/=0)) EXIT Loop_3_2
                  END DO Loop_3_2
               END IF

               IF ((endfg == 0) .AND. (donefg == 0)) THEN
                  !           check for comparison operator
                  charfg = 0
                  i = 0
                  Loop_3_3: DO
                     i = i + 1
                     IF (Ucibuf(Bufpos:Bufpos) == compop(i)) THEN
                        !               found part of a comparison operator
                        IF (Itmtyp == 8) THEN
                           !                 comparison operator continues
                           Citem(itpos:itpos) = compop(i)
                           Bufpos = Bufpos + 1
                           itpos = itpos + 1
                        ELSE
                           !                 was reading a word or number, so found end
                           donefg = 1
                        END IF
                        charfg = 1
                     END IF
                     IF ((i >= 4) .OR. (charfg/=0)) EXIT Loop_3_3
                  END DO Loop_3_3
               END IF

               IF ((charfg == 0) .AND. (endfg == 0) .AND. (donefg == 0)) THEN
                  !           current character is not a special character
                  IF (Itmtyp == 0) THEN
                     !             word continues
                     Citem(itpos:itpos) = Ucibuf(Bufpos:Bufpos)
                     Bufpos = Bufpos + 1
                     itpos = itpos + 1
                  ELSE
                     !             comparison code is over
                     donefg = 1
                  END IF
               END IF
               !         check for space
            ELSE IF (Ucibuf(Bufpos:Bufpos) == space) THEN
               !           still in trailing spaces
               Bufpos = Bufpos + 1
            ELSE
               !           found end of trailing spaces
               donefg = 1

            END IF

            IF (itpos > 10) THEN
               !         filled up item
               donefg = 1
               itpos = 10
            END IF
            !         reached end of line
            IF (Bufpos > Buflen) donefg = 1

            !     end do-until loop
            IF (donefg/=0) THEN

               IF (Itmtyp == 0) THEN
                  !       must determine type of word
                  IF (Citem(1:itpos) == "AND") THEN
                     !         found logical operator AND
                     Itmtyp = 9
                  ELSE IF (Citem(1:itpos) == "OR") THEN
                     !         found logical operator OR
                     Itmtyp = 10
                  ELSE IF (Citem(1:itpos) == "THEN") THEN
                     !         found delimiter
                     Itmtyp = 11
                  ELSE
                     !         assume quantity
                     Itmtyp = 7
                  END IF
               END IF
               EXIT Loop_1_4
            END IF
         END DO
      END IF
   END DO Loop_1_4

END SUBROUTINE spitem


SUBROUTINE pspuml(Ucibuf, Messu, Outlev, Msgfl, Sclu, Spout, Curblk, Ecount)
   USE hspf_special_instruction_state, ONLY: spumin, &
         spumpt, &
         spoutm, &
         spumir
   USE hspf_special_quantity_state, ONLY: mxspvq, &
         nvqd, &
         uvqnm1
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     read and process mfact change record from ucifl

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Curblk
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIBUF - buffer containing current record from uci file
   !     MESSU  - unit number to write messages on
   !     OUTLEV - output level
   !     MSGFL  - unit number for file containing error messages
   !     SCLU   - cluster in file containing error text
   !     SPOUT  - runtime Special Action output level
   !     CURBLK - current logic block - 0 if unconditional, error if not
   !     ECOUNT - error count

   !  + + + COMMON BLOCKS + + +
   !     user defined variable quantity definitions

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: cmulvl
   CHARACTER(1), DIMENSION(80) :: ebuf1
   CHARACTER(80) :: ebuff
   INTEGER :: errflg, i, i80, ival, mfuvq, sgrp, typcod
   REAL :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ebuff, ebuf1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL mkquan, omsg, omstc, omsti

   !     + + + HISTORY + + +
   !     2004/12/20 - jlk&pbd - initial implementation

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i80 = 80
   errflg = 0
   !     save special action output level in common
   SPoutm = Spout

   IF (Curblk/=0) THEN
      !       error - mfact updates cannot be within a logical condition
      errflg = 1
      ebuff = Ucibuf
      CALL omstc(i80, ebuf1)
      sgrp = 110
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

   IF (errflg == 0) THEN
      !       try to process this record
      SPumpt = SPumpt + 1
      IF (SPumpt > MXSPUM) THEN
         !         error - too many mfact update records
         errflg = 1
         CALL omsti(MXSPUM)
         sgrp = 109
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      END IF
   END IF

   IF (errflg == 0) THEN
      !       read line
      !       WRITE(99,*) 'PSPUML:about to read uci'
      READ(Ucibuf, 99001, ERR=50)(SPumin(i, SPumpt), i = 1, 9), cmulvl, &
            (SPumin(i, SPumpt), i = 11, 25)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(5X, a4, a2, i4, 2(a4, a2), 2I2, a10, a1, 1X, a4, a2, i4, 2(a4, a2), 2I2, i4, 4I2)
      !       WRITE(99,*) ' PSPUML:read uci into',SPUMPT
      GOTO 100
      !         error - read format
      50 ebuff = Ucibuf
      CALL omstc(i80, ebuf1)
      sgrp = 108
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      errflg = 1

      !       read value - format depends on type.
      100 rval = 0.0
      ival = 0
      mfuvq = 0
      i = MXSPVQ * 6
      typcod = 3
      !       write (MESSU,*) 'Before MKQUAN for MFUVQ:SPOUT',SPOUT
      CALL mkquan(Messu, Msgfl, Sclu, i, UVqnm1, NVqd, typcod, Spout, cmulvl, errflg, Ecount, &
            ival, rval, mfuvq)
      SPumir(10, SPumpt) = rval
      SPumin(26, SPumpt) = mfuvq
      IF (Spout >= 10) THEN
         !         echo action info
         IF (mfuvq/=0) THEN
            !           variable
            WRITE(Messu, *) "  mfact uvq", mfuvq
         ELSE
            !           real
            WRITE(Messu, *) "  mfact value", rval
         END IF
      END IF

      IF (Spout >= 0 .AND. errflg == 0) THEN
         !         echo initial read
         WRITE(Messu, 99002)

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT("  MFACT UPDATE record processed")
         WRITE(Messu, 99003)(SPumin(i, SPumpt), i = 1, 9)
         99003 FORMAT("   SVOL :", a4, a2, ": SNUM :", i4, ": SGRPN ", a4, a2, ": SGRPN :", a4, a2,&
               ": SMEMSB :", 2I3)
         WRITE(Messu, 99004)(SPumin(i, SPumpt), i = 12, 20)
         99004 FORMAT("   TVOL :", a4, a2, ": TNUM :", i4, ": TGRPN ", a4, a2, ": TGRPN :", a4, a2,&
               ": TMEMSB :", 2I3)
         WRITE(Messu, 99005)(SPumin(i, SPumpt), i = 21, 25), SPumir(10, SPumpt), SPumin(11, SPumpt)
         99005 FORMAT("   MDATE :", i4, 4I3, ": MFACT :", g10.4, ": FUNC :", a1)
         IF (mfuvq/=0) THEN
            WRITE(Messu, 99006) SPumin(26, SPumpt)
            99006 FORMAT("   MFUVQ :", i6)
         END IF
      END IF
   END IF

   !       ignore this record
   IF (errflg/=0) SPumpt = SPumpt - 1

END SUBROUTINE pspuml


SUBROUTINE pspumk(Sdatim, Ndamon)
   USE hspf_special_instruction_state, ONLY: spumin, &
         spumpo, &
         spumpt, &
         nspum, &
         nspunm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     sort the mult update instructions by date

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SDATIM - starting date/time
   !     NDAMON - no. of days in each month of calendar year

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, mindx, sortop
   INTEGER, ALLOCATABLE, DIMENSION(:) :: spumdx

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL asrti, diftim

   !     + + + HISTORY + + +
   !     2004/12/20 - jlk&pbd - initial implementation

   !     + + + INPUT FORMATS + + +

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(a, (10I8))

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ALLOCATE(spumdx(MXSPUM))

   NSpum = SPumpt
   NSpunm = 0

   !     determine offset from start of run for each instruction
   mindx = 0
   DO i = 1, NSpum
      IF (SPumin(21, i) > 0) THEN
         !         dated - get intervals from start date
         CALL diftim(Sdatim, SPumin(21, i), Ndamon, spumdx(i))
         !           track earliest dated action if any
         IF (spumdx(i) < mindx) mindx = spumdx(i)
      END IF
   END DO

   DO i = 1, NSpum
      IF (SPumin(21, i) == 0) THEN
         !         undated - set index to just before earliest dated and count
         spumdx(i) = mindx - 1
         NSpunm = NSpunm + 1
      END IF
   END DO

   !     sort special action mult instructions in place by date
   sortop = 0
   CALL asrti(sortop, NSpum, spumdx, SPumpo)

   !     determine where to start dated actions
   SPumpt = 1
   DO WHILE (spumdx(SPumpo(SPumpt)) < 0 .AND. SPumpt < NSpum)
      !       start dated with instructions at or after beginning of run
      !       skipping over undated actions
      SPumpt = SPumpt + 1
   END DO

   !     WRITE(99,*)    ' PSPUMK:NSPUM,SPUMPT',NSPUM,SPUMPT
   !     WRITE(99,2000) ' PSPUMK:SPUMDX:',(SPUMDX(I),I=1,NSPUM)
   !     WRITE(99,2000) ' PSPUMK:SPUMPO:',(SPUMPO(I),I=1,NSPUM)

END SUBROUTINE pspumk


SUBROUTINE speclm(Messu, Datim, Fopkey, Lopkey, Osupm, Mupfg)
   USE hspf_special_instruction_state, ONLY: spumin, &
         spumpo, &
         spumpt, &
         nspum, &
         nspunm, &
         spoutm, &
         spumir
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     look for update to mfactr from special actions, update if found

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN), DIMENSION(6) :: Datim
   INTEGER, INTENT(IN) :: Fopkey
   INTEGER, INTENT(IN) :: Lopkey
   INTEGER, INTENT(IN), DIMENSION(11, Lopkey) :: Osupm
   INTEGER, INTENT(OUT) :: Mupfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     DATIM  - current date and time of day
   !     FOPKEY - pointer to first operation in osuper file
   !     LOPKEY - pointer to last operation in osuper file
   !     OSUPM  - osuper file
   !     MUPFG  - flag indicating if we just updated an mfactr

   !  + + + COMMON BLOCKS + + +
   !     user defined variable quantity definitions

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chknxt, dofg, i, i0, i1, i2, i5, i6, idelt, j, mfuvq, nspumn, nvals, snum, spivl, &
         spumpx, tnum, undcnt
   CHARACTER(1) :: func
   REAL :: mult
   INTEGER, DIMENSION(6) :: sdatim, tmpdat
   CHARACTER(6) :: sgrpn, smemn, svol, tgrpn, tmemn, tvol
   INTEGER, DIMENSION(2) :: smemsb, tmemsb

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   99003 FORMAT(1X, a, 2I4, i5, 5(i3))

   EXTERNAL copyi, exdate, gtquan, timdif, updmft

   !     + + + HISTORY + + +
   !     2004/12/20 - jlk&pbd - initial implementation

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i5 = 5
   i6 = 6
   Mupfg = 0

   !     WRITE(*,*) 'SPECLM:entry:SPUMPT,SPUMPO,DATIM,NSPUM,NSPUNM:',
   !    1                       SPUMPT,SPUMPO(SPUMPT),DATIM,NSPUM,
   !    2                       NSPUNM
   !     READ(*,*) CH

   IF (NSpunm > 0 .OR. SPumpt > 0) THEN
      !       have some of these types of special actions

      undcnt = 0
      Loop_1_1: DO
         dofg = 0
         chknxt = 0
         IF (undcnt < NSpunm) THEN
            !           do next undated action
            undcnt = undcnt + 1
            spumpx = SPumpo(undcnt)
            dofg = 1
            !           WRITE(*,*) ' SPECLM:undated',UNDCNT,' of',NSPUNM
            !           READ(*,*) CH
         ELSE IF (SPumpt >= 1) THEN
            !           get next dated action if any
            spumpx = SPumpo(SPumpt)
            !           WRITE(*,*) ' SPECLM:next SPUMPT,SPUMPX',SPUMPT,SPUMPX,
            !    1                 ' at',(SPUMIN(J,SPUMPX),J=21,25)
            !           READ(*,*) CH
            !           see if the next one applies to this date
            CALL copyi(i5, SPumin(21, spumpx), tmpdat)
            tmpdat(6) = 0
            CALL timdif(Datim, tmpdat, i2, i1, nvals)
            !           WRITE(*,*) ' SPECLM:NVALS:',NVALS
            !           READ(*,*) CH
            !             this change is to occur now
            !             WRITE(*,*) ' SPECLM:doing a dated mult:',DATIM
            !             READ(*,*) CH
            IF (nvals == 0) dofg = 2
         END IF

         IF (dofg >= 1) THEN
            !           convert source and target from the update request
            WRITE(svol, 99001) SPumin(1, spumpx), SPumin(2, spumpx)
            snum = SPumin(3, spumpx)
            WRITE(sgrpn, 99001) SPumin(4, spumpx), SPumin(5, spumpx)
            WRITE(smemn, 99001) SPumin(6, spumpx), SPumin(7, spumpx)
            smemsb(1) = SPumin(8, spumpx)
            smemsb(2) = SPumin(9, spumpx)

            WRITE(tvol, 99001) SPumin(12, spumpx), SPumin(13, spumpx)
            tnum = SPumin(14, spumpx)
            WRITE(tgrpn, 99001) SPumin(15, spumpx), SPumin(16, spumpx)
            WRITE(tmemn, 99001) SPumin(17, spumpx), SPumin(18, spumpx)
            tmemsb(1) = SPumin(19, spumpx)
            tmemsb(2) = SPumin(20, spumpx)

            WRITE(func, 99002) SPumin(11, spumpx)
            99002 FORMAT(a1)
            mfuvq = SPumin(26, spumpx)
            IF (mfuvq/=0) THEN
               !             fetch variable multiplier
               CALL exdate(Osupm(2, 1), sdatim)
               sdatim(6) = 0
               idelt = Osupm(5, 3)
               CALL timdif(sdatim, Datim, i2, idelt, spivl)
               !             this gets minutes
               !             do we need to add one to SPIVL?
               IF (spivl > 0) CALL gtquan(mfuvq, spivl, i0, SPoutm, Messu, i, mult, j)
            ELSE
               !             use constant multiplier
               mult = SPumir(10, spumpx)
            END IF

            !             WRITE(*,*) ' SPECLM:afterUpdate:SPUMPT,SPUMPX,NSPUNM,NSPUM',
            !    1                     SPUMPT,SPUMPX,NSPUNM,NSPUM
            !             READ(*,*) CH
            !             skip first interval since required MFUVQ is not yet defined
            !             this leaves MULT at initial value in UCI
            IF (mfuvq == 0 .OR. spivl > 0) CALL updmft(Messu, i0, Fopkey, Lopkey, Osupm, svol, &
                  snum, sgrpn, smemn, smemsb, tvol, tnum, tgrpn, tmemn, tmemsb, mult, func, &
                  Datim, SPoutm)

            IF (dofg == 2) THEN
               !             dated action - update pointers
               IF (SPumpt < NSpum) THEN
                  !               there are more to come
                  SPumpt = SPumpt + 1
                  chknxt = 1
               ELSE
                  !               this was the last one
                  SPumpt = 0
               END IF
            ELSE IF (dofg == 1) THEN
               !             undated
               !               there are either more undated or there are dated coming
               IF (undcnt < nspumn .OR. NSpum > nspumn) chknxt = 1
            END IF
            Mupfg = 1
         END IF
         !         if the next one is on the same date, update it too
         IF (chknxt/=1) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(a4, a2)

END SUBROUTINE speclm


SUBROUTINE updmft(Messu, Arcfil, Fopkey, Lopkey, Osupm, Svol, Snum, Sgrpn, Smemn, Smemsb, Tvol, &
      Tnum, Tgrpn, Tmemn, Tmemsb, Mult, Func, Datim, Spoutm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     update mfactor for the input source and target

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Arcfil
   INTEGER, INTENT(IN) :: Fopkey
   INTEGER, INTENT(IN) :: Lopkey
   INTEGER, INTENT(IN), DIMENSION(11, Lopkey) :: Osupm
   CHARACTER(6), INTENT(IN) :: Svol
   INTEGER, INTENT(IN) :: Snum
   CHARACTER(6), INTENT(IN) :: Sgrpn
   CHARACTER(6), INTENT(IN) :: Smemn
   INTEGER, INTENT(IN), DIMENSION(2) :: Smemsb
   CHARACTER(6), INTENT(IN) :: Tvol
   INTEGER, INTENT(IN) :: Tnum
   CHARACTER(6), INTENT(IN) :: Tgrpn
   CHARACTER(6), INTENT(IN) :: Tmemn
   INTEGER, INTENT(IN), DIMENSION(2) :: Tmemsb
   REAL, INTENT(IN) :: Mult
   CHARACTER(1), INTENT(IN) :: Func
   INTEGER, INTENT(IN), DIMENSION(6) :: Datim
   INTEGER, INTENT(IN) :: Spoutm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write messages on
   !     ARCFIL - unit number of archive file
   !     FOPKEY - pointer to first operation in osuper file
   !     LOPKEY - pointer to last operation in osuper file
   !     OSUPM  - osuper file
   !     SVOL   - source volume name
   !     SNUM   - source volume number (eg 101)
   !     SGRPN  - source group name
   !     SMEMN  - source member name
   !     SMEMSB - source member subscripts
   !     TVOL   - target volume name
   !     TNUM   - target volume number
   !     TGRPN  - target group name
   !     TMEMN  - target member name
   !     TMEMSB - target member subscripts
   !     MULT   - new multiplication factor
   !     FUNC   - mfact change function
   !     DATIM  - current date/time
   !     SPOUTM - special action output level

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(6), DIMENSION(11), SAVE :: oplib

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, abarea, aratio, olda
   INTEGER :: ekey, i, i220, imatch, istep, j, k, key, omcode, sid, skey, sopin, tid, topin
   CHARACTER(255) :: fmsg, smsg
   INTEGER, DIMENSION(220) :: rec
   CHARACTER(6) :: sgrpnx, smemnx, svolx, tgrpnx, tmemnx, tvolx

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rec(135), a), (rec(210), aratio), (rec(220), abarea)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA oplib/"PERLND", "IMPLND", "RCHRES", "COPY  ", "PLTGEN", "DISPLY", "DURANL", "GENER ", &
         "MUTSIN", "BMPRAC", "REPORT"/

   !  + + + EXTERNALS + + +
   EXTERNAL gettsi, hdmes3, puttsi

   !     + + + HISTORY + + +
   !     2004/12/20 - jlk&pbd - initial implementation

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     to status monitor
   WRITE(smsg, *) " UPDMFT:entry:FOPKEY,LOPKEY", Fopkey, Lopkey
   CALL hdmes3(6, smsg)

   i220 = 220

   !     keep original source and target id from update request
   sid = Snum
   tid = Tnum
   !     dummy source and target operation index
   sopin = 0
   topin = 0

   !     the snum and tnum that we are looking for are the true
   !     operation numbers such as 101 for PERLND 101.  if svol or
   !     tvol are hspf operation names, then look thru osupm for
   !     that operation type and number.  the index of osupm is
   !     the number that is used in the time series instruction.

   omcode = 0
   DO j = 1, 11
      !         it is an operation name
      IF (Svol == oplib(j)) omcode = j
   END DO
   IF (omcode > 0) THEN
      Loop_1_1: DO j = Fopkey, Lopkey
         IF ((Osupm(1, j) == omcode) .AND. (Osupm(2, j) == Snum)) THEN
            !           this is the jth operation, use to match tsins
            sid = j - Fopkey + 1
            sopin = j
            !           WRITE(99,*) "  SOP:",OMCODE,SNUM,SID
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   !     to status monitor
   WRITE(smsg, *) " UPDMFT:found SID:", sid, sopin
   CALL hdmes3(6, smsg)

   omcode = 0
   DO j = 1, 11
      !         it is an operation name
      IF (Tvol == oplib(j)) omcode = j
   END DO

   IF (omcode > 0) THEN
      Loop_1_2: DO j = Fopkey, Lopkey
         IF ((Osupm(1, j) == omcode) .AND. (Osupm(2, j) == Tnum)) THEN
            !           this is the jth operation, use to match tsins
            tid = j - Fopkey + 1
            topin = j
            !           WRITE(99,*) "  TOP:",OMCODE,TNUM,TID
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

   !     to status monitor
   WRITE(smsg, *) " UPDMFT:found TID:", tid, topin
   CALL hdmes3(6, smsg)

   !     check instructions related to source and target operation only
   !       no appropriate sources
   IF (sopin == 0) sopin = topin
   !       no appropriate targets
   IF (topin == 0) topin = sopin

   IF (sopin/=0) THEN
      !       WRITE(99,*) "  FAIL-NO MATCH"
      !       look for time series instructions matching this source/target

      !       to status monitor
      WRITE(smsg, *) " UPDMFT:loop to match instructions,SOPIN,TOPIN:", sopin, topin
      CALL hdmes3(6, smsg)

      istep = topin - sopin
      IF (istep == 0) istep = 1
      Loop_1_3: DO i = sopin, topin, istep
         skey = Osupm(3, i)
         ekey = Osupm(4, i)
         key = skey
         20 IF (key/=0) THEN
            !             WRITE(99,*) 'UPDMFT:KEY:0:SKIP',I
            !             WRITE(99,*) ' UPDMFT:GETTSI:KEY',KEY
            CALL gettsi(i220, key, rec)

            WRITE(svolx, 99001) rec(201), rec(202)
            WRITE(tvolx, 99001) rec(211), rec(212)

            IF (svolx/="      " .AND. tvolx/="      ") THEN
               !               skip the blanks, they have been set to blanks
               !               because they are not the timeseries instructions
               !               we want to modify
               !                WRITE(99,*) "  FAIL:BLANKS"
               !               see if this one matches the one we're looking for
               !                WRITE(99,*) 'SVOL: ' // SVOL      // ":" // SVOLX
               !                WRITE(99,*) 'SNUM: ' ,  SID       ,  ":" , REC(203)
               !                WRITE(99,*) 'SGRPN:' // SGRPN     // ":" // SGRPNX
               !                WRITE(99,*) 'SMEMN:' // SMEMN     // ":" // SMEMNX
               !                WRITE(99,*) 'SMSB1:' ,  SMEMSB(1) ,  ":" , REC(208)
               !                WRITE(99,*) 'SMSB2:' ,  SMEMSB(2) ,  ":" , REC(209)
               !                WRITE(99,*) 'TVOL: ' // TVOL      // ":" // TVOLX
               !                WRITE(99,*) 'TNUM: ' ,  TID       ,  ":" , REC(213)
               !                WRITE(99,*) 'TGRPN:' // TGRPN     // ":" // TGRPNX
               !                WRITE(99,*) 'TMEMN:' // TMEMN     // ":" // TMEMNX
               !                WRITE(99,*) 'TMSB1:' ,  TMEMSB(1) ,  ":" , REC(218)
               !                WRITE(99,*) 'TMSB2:' ,  TMEMSB(2) ,  ":" , REC(219)

               imatch = 1
               IF (Svol/=svolx .AND. Svol/="      ") THEN
                  imatch = 0
                  fmsg = "  FAIL:SVOL: " // Svol // ":" // svolx
                  GOTO 40
               END IF

               IF (sid/=rec(203) .AND. sid/=0) THEN
                  imatch = 0
                  WRITE(fmsg, *) "  FAIL:SNUM:", sid, ":", rec(203)
                  GOTO 40
               END IF

               WRITE(sgrpnx, 99001) rec(204), rec(205)
               IF (Sgrpn/=sgrpnx .AND. Sgrpn/="      ") THEN
                  imatch = 0
                  fmsg = "  FAIL:SGRPN:" // Sgrpn // ":" // sgrpnx
                  GOTO 40
               END IF

               WRITE(smemnx, 99001) rec(206), rec(207)
               IF (Smemn/=smemnx .AND. Smemn/="      ") THEN
                  imatch = 0
                  fmsg = "  FAIL:SMEMNM:" // Smemn // ":" // smemnx
                  GOTO 40
               END IF

               IF (Smemsb(1)/=rec(208) .AND. Smemsb(1)/=0) THEN
                  imatch = 0
                  WRITE(fmsg, *) "  FAIL:SMEMSB1:", Smemsb(1), ":", rec(208)
                  GOTO 40
               END IF

               IF (Smemsb(2)/=rec(209) .AND. Smemsb(2)/=0) THEN
                  imatch = 0
                  WRITE(fmsg, *) "  FAIL:SMEMSB2:", Smemsb(2), ":", rec(209)
                  GOTO 40
               END IF

               IF (Tvol/=tvolx .AND. Tvol/="      ") THEN
                  imatch = 0
                  fmsg = "  FAIL:TVOL" // Tvol // ":" // tvolx
                  GOTO 40
               END IF

               IF (tid/=rec(213) .AND. tid/=0) THEN
                  imatch = 0
                  WRITE(fmsg, *) "  FAIL:TNUM:", tid, ":", rec(213)
                  GOTO 40
               END IF

               WRITE(tgrpnx, 99001) rec(214), rec(215)
               IF (Tgrpn/=tgrpnx .AND. Tgrpn/="      ") THEN
                  imatch = 0
                  fmsg = "  FAIL:TGRPN:" // Tgrpn // ":" // tgrpnx
                  GOTO 40
               END IF

               WRITE(tmemnx, 99001) rec(216), rec(217)
               IF (Tmemn/=tmemnx .AND. Tmemn/="      ") THEN
                  imatch = 0
                  fmsg = "  FAIL:TMEMN:" // Tmemn // ":" // tmemnx
                  GOTO 40
               END IF

               IF (Tmemsb(1)/=rec(218) .AND. Tmemsb(1)/=0) THEN
                  imatch = 0
                  WRITE(fmsg, *) "  FAIL:TMEMSB1:", Tmemsb(1), ":", rec(218)
                  GOTO 40
               END IF

               IF (Tmemsb(2)/=rec(219) .AND. Tmemsb(2)/=0) THEN
                  imatch = 0
                  WRITE(fmsg, *) "  FAIL:TMEMSB2:", Tmemsb(2), ":", rec(219)
                  GOTO 40
               END IF

               IF (imatch == 1) THEN
                  !                 it matches, so update accordingly
                  !                 WRITE(99,2030) '  SPECACT:UPDMFT:b4 upd mfact, ' //
                  !    $               'a, aratio, mult, func ',a,aratio,mult,func
                  olda = a
                  IF (Func == "=") THEN
                     a = aratio * Mult
                  ELSE IF (Func == "+") THEN
                     a = a + (aratio * Mult)
                  ELSE IF (Func == "-") THEN
                     a = a - (aratio * Mult)
                  ELSE IF (Func == "*") THEN
                     a = a * Mult
                  ELSE
                     !                   WRITE(99,*) '  unknown mfactr function "',
                     !    $                               FUNC,'" cant update'
                     IF (Messu > 0) WRITE(Messu, *) 'Unknown MFACTR function"', Func, &
                           '" cant update'
                     EXIT Loop_1_3
                  END IF
                  !                 WRITE(99,*) ' UPDMFT:PUTTSI:KEY',KEY
                  CALL puttsi(i220, key, rec)

                  IF (Messu > 0 .AND. Spoutm >= 1) THEN
                     WRITE(Messu, 99002)(Datim(k), k = 1, 5)
                     99002 FORMAT(/, " SPEC-ACT: MFACT AT ", i10, "/", i2, "/", i2, i3, ":", i2)
                     WRITE(Messu, 99003) Svol, Snum, sgrpnx, smemnx, rec(208), rec(209), Tvol, &
                           Tnum, tgrpnx, tmemnx, rec(218), rec(219), Func, Mult, olda, &
                           olda / aratio, aratio, key
                     99003 FORMAT(2X, 2(1X, a6, i4, 1X, a6, 1X, a6, 2I2), 1X, a1, 4E12.4, i5)

                  END IF

                  IF (Arcfil > 0) THEN
                     !                   write to archive file
                     WRITE(Arcfil, 99004) Datim(1), Datim(2), Datim(3), Datim(4), Datim(5), Svol, &
                           Snum, sgrpnx, smemnx, rec(208), rec(209), Tvol, Tnum, tgrpnx, tmemnx, &
                           rec(218), rec(219), Func, Mult, olda, olda / aratio, aratio, key
                     99004 FORMAT(i5, 4I3, 2(1X, a6, i4, 1X, a6, 1X, a6, 2I2), 1X, a1, 4E12.4, i5)
                  END IF

                  WRITE(smsg, 99005) "  SPECACT:UPDMFT:af upd mfact," // &
                        " a, aratio, mult, func ", a, aratio, Mult, Func, key
                  99005 FORMAT(1X, a, 3(1X, g10.4), 1X, a, i6)
                  !                 WRITE(99,*) SMSG
                  CALL hdmes3(6, smsg)

               END IF

               !               quick exit on no match
               !               WRITE(99,*) FMSG

            END IF
         END IF
         40 key = key + 1
         IF (key <= ekey) GOTO 20
      END DO Loop_1_3

   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(a4, a2)

   !     WRITE(99,*) ' UPDMFT:exit'

END SUBROUTINE updmft


SUBROUTINE speclx(Curdat, Delt, Nxtfg, Inspac)
   USE hspf_special_instruction_state, ONLY: spumin, &
         spumpo, &
         spumpt, &
         nspunm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PSPINS.INC'

   !  + + + PURPOSE + + +
   !     see if we need to update an mfact in this next run interval

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Curdat
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Nxtfg
   INTEGER, INTENT(INOUT) :: Inspac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CURDAT - current date within this run
   !     DELT   - time step of run in minutes
   !     NXTFG  - 0 if call before SPECLM, 1 if call after
   !     INSPAC - number of intervals to get to next mfact special action

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(6) :: datim
   INTEGER :: i2, spumpx

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2

   !     WRITE(99,*) ' SPECLX:entry', SPUMPT

   Inspac = -1

   IF (NSpunm > 0) THEN
      !       there are undated - force this interval (before) or next (after)
      Inspac = Nxtfg
   ELSE IF (SPumpt > 0) THEN
      !       have some dated mult special actions

      spumpx = SPumpo(SPumpt)

      datim(1) = SPumin(21, spumpx)
      datim(2) = SPumin(22, spumpx)
      datim(3) = SPumin(23, spumpx)
      datim(4) = SPumin(24, spumpx)
      datim(5) = SPumin(25, spumpx)
      datim(6) = 0

      CALL timdif(Curdat, datim, i2, Delt, Inspac)
   END IF

   !     WRITE(99,*) ' SPECLX:INSPAC:', INSPAC

END SUBROUTINE speclx
