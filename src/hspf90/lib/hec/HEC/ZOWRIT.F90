SUBROUTINE zowrit(Ifltab, Cpath, Npath, Nihead, Nchead, Nuhead, Ndata)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         kperm, &
         kfsize, &
         kdead, &
         klwdat, &
         klwtim, &
         kbnsiz, &
         kfilew, &
         kiqual, &
         klpatl, &
         kbainf, &
         kbnhea, &
         kbndat, &
         kblnda, &
         kbres1, &
         kicomp, &
         kbsadd, &
         kistat, &
         kinpat, &
         kipath, &
         kiadat, &
         kilnda, &
         kindat, &
         kitype, &
         kiver, &
         kiprog, &
         kidate, &
         kitime, &
         kiaihe, &
         kinihe, &
         kiache, &
         kinche, &
         kiauhe, &
         kinuhe, &
         kiprec
   USE hec_zdssbz_state, ONLY: jbuff, &
         lsbuff
   USE hec_zdsscz_state, ONLY: ctime, &
         cdate, &
         cprog, &
         ctag
   USE hec_zdssnz_state, ONLY: nprogc, &
         ndatec, &
         ntimec, &
         nperm, &
         ninfo, &
         nldata, &
         icomp, &
         iqual, &
         nsize
   USE hec_zdssiz_state, ONLY: ipbadd, &
         ipnbin, &
         info, &
         izero, &
         ihash, &
         jpnbin, &
         nppwrd, &
         npmwrd, &
         irenam, &
         itype, &
         iprec
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(IN) :: Nihead
   INTEGER, INTENT(IN) :: Nchead
   INTEGER, INTENT(IN) :: Nuhead
   INTEGER, INTENT(IN) :: Ndata
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: ctpath
   INTEGER :: i, isize, jchead, jdata, jihead, jsize, juhead, np
   LOGICAL :: lwbin, lwperm
   INTEGER(KIND=INT32) :: nadd
   EXTERNAL chrhol, hol2ch, zdebug, zerror, zgtrec, zptrec
   !
   ! End of declarations
   !
   !     Main routine for re-writing an old record to a DSS file
   !     Not user callable (Use ZWRITX)

   !     Written by Bill Charley, HEC, June 1989

   !ADD C.ZDSSKZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), NADD

   !     INTEGER IFLTAB(*)

   IF (MLevel >= 12) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath(1:Npath), Nihead, Nchead, Nuhead, &
         Ndata
   99001 FORMAT(/, t10, "-----DSS---Debug: Enter ZOWRIT,  Unit:", i4, /, /, t12, "Pathname: ", a, /&
         , &
         t12, "NIHEAD:", i5, ", NCHEAD:", i5, ", NUHEAD:", i5, ", NDATA:", i5)

   Ifltab(KBsadd) = Ifltab(KFsize)
   ctpath = Cpath
   lwperm = .FALSE.
   lwbin = .FALSE.

   !     Update the file's last written date and time, if needed
   IF (Ifltab(KFilew) == 1) THEN
      CALL chrhol(CDate, 1, NDatec, Ifltab(KLwdat), 1)
      CALL chrhol(CTime, 1, NTimec, Ifltab(KLwtim), 1)
      Ifltab(KFilew) = 0
      lwperm = .TRUE.
   END IF

   !     Save the pathname bin in memory, in case it needs to be rewritten
   LSbuff(JBuff) = .TRUE.

   !     Read the information block
   nadd = IPnbin(JPnbin + NPpwrd + KBainf)
   CALL zgtrec(Ifltab, INfo, NInfo + NPpwrd, nadd, .TRUE.)

   !     Double check to see that this is the correct pathname
   IF (Npath == INfo(KInpat)) THEN
      CALL hol2ch(INfo(KIpath), ctpath, NPmwrd)
      IF (Cpath(1:Npath) == ctpath(1:Npath)) THEN

         !     Get Size information
         jdata = INfo(NPpwrd + KIndat)
         jihead = INfo(NPpwrd + KInihe)
         jchead = INfo(NPpwrd + KInche)
         juhead = INfo(NPpwrd + KInuhe)

         !     See if old size is same as new
         NSize = Ndata + Nihead + Nchead + Nuhead
         jsize = jdata + jihead + jchead + juhead

         !     If the new size is greater than the old, write the new data
         !     at the end of the file, and mark the old as dead space.
         IF (NSize > jsize) THEN
            !     Mark and store old info block as deleted
            INfo(KIstat) = -1
            !     Store old information block
            IF (MLevel >= 14) WRITE(MUnit, *) "-ZOWRIT: Store old obsolete info"
            CALL zptrec(Ifltab, INfo, NInfo + NPpwrd, nadd, .FALSE.)

            Ifltab(KDead) = Ifltab(KDead) + jsize + NPpwrd + NInfo
            !     Update the size and locations in the pathname bin
            IPnbin(JPnbin + NPpwrd + KBainf) = Ifltab(KFsize)
            IPnbin(JPnbin + NPpwrd + KBnhea) = Nuhead
            IPnbin(JPnbin + NPpwrd + KBndat) = Ndata
            IF (NLdata > 0) THEN
               IPnbin(JPnbin + NPpwrd + KBlnda) = NLdata
            ELSE
               IPnbin(JPnbin + NPpwrd + KBlnda) = Ndata
            END IF
            !     Flag that this bin and the permanent sections need to be updated
            lwbin = .TRUE.
            lwperm = .TRUE.
            Ifltab(KLpatl) = 0

            !     New size equal or less than old.
            !     If sizes have changed, update pathname bin
         ELSE IF ((jdata/=Ndata) .OR. (juhead/=Nuhead)) THEN
            IPnbin(JPnbin + NPpwrd + KBnhea) = Nuhead
            IPnbin(JPnbin + NPpwrd + KBndat) = Ndata
            Ifltab(KLpatl) = 0
            IF (NLdata > 0) THEN
               IPnbin(JPnbin + NPpwrd + KBlnda) = NLdata
            ELSE
               IPnbin(JPnbin + NPpwrd + KBlnda) = Ndata
            END IF
            lwbin = .TRUE.
         END IF

         !     The Pathname bin has been changed - store new copy on disk
         IF (lwbin) THEN
            IF (MLevel >= 14) WRITE(MUnit, *) "-ZOWRIT:  new size, update bin"
            i = int(Ifltab(KBnsiz))
            CALL zptrec(Ifltab, IPnbin, i, IPbadd, .TRUE.)
         END IF

         !     If the new size is less, update the amount of dead space
         !     in the file
         IF (NSize < jsize) THEN
            Ifltab(KDead) = Ifltab(KDead) + jsize - NSize
            lwperm = .TRUE.
         END IF

         IF (NSize > jsize) THEN

            !     Header and data arrays larger than old - need to write new
            !     one at end of file (along with header and data).
            INfo(KIstat) = 1
            Ifltab(KFsize) = Ifltab(KFsize) + NInfo + NPpwrd
            !     Update block with new location of data and header
            !     Store the header array location and length
            INfo(NPpwrd + KIaihe) = Ifltab(KFsize)
            INfo(NPpwrd + KInihe) = Nihead
            Ifltab(KFsize) = Ifltab(KFsize) + Nihead
            INfo(NPpwrd + KIache) = Ifltab(KFsize)
            INfo(NPpwrd + KInche) = Nchead
            Ifltab(KFsize) = Ifltab(KFsize) + Nchead
            INfo(NPpwrd + KIauhe) = Ifltab(KFsize)
            INfo(NPpwrd + KInuhe) = Nuhead
            Ifltab(KFsize) = Ifltab(KFsize) + Nuhead
            !     Store the data array location and length
            INfo(NPpwrd + KIadat) = Ifltab(KFsize)
            INfo(NPpwrd + KIndat) = Ndata
            IF (NLdata > 0) THEN
               INfo(NPpwrd + KIlnda) = NLdata
            ELSE
               INfo(NPpwrd + KIlnda) = Ndata
            END IF
            Ifltab(KFsize) = Ifltab(KFsize) + Ndata

         ELSE

            !     Save header and data location in case they have changed
            INfo(NPpwrd + KInihe) = Nihead
            INfo(NPpwrd + KIache) = INfo(NPpwrd + KIaihe) + Nihead
            INfo(NPpwrd + KInche) = Nchead
            INfo(NPpwrd + KIauhe) = INfo(NPpwrd + KIache) + Nchead
            INfo(NPpwrd + KInuhe) = Nuhead
            INfo(NPpwrd + KIadat) = INfo(NPpwrd + KIauhe) + Nuhead
            INfo(NPpwrd + KIndat) = Ndata

         END IF

         !     Update last written date, time, version, and program
         CALL chrhol(CDate, 1, NDatec, INfo(NPpwrd + KIdate), 1)
         CALL chrhol(CTime, 1, NTimec, INfo(NPpwrd + KItime), 1)
         INfo(NPpwrd + KIver) = INfo(NPpwrd + KIver) + 1
         INfo(NPpwrd + KItype) = IType
         INfo(NPpwrd + KIcomp) = IComp
         INfo(NPpwrd + KIqual) = IQual
         INfo(NPpwrd + KIprec) = IPrec
         CALL chrhol(CProg, 1, NProgc, INfo(NPpwrd + KIprog), 1)

         !     Store the information block
         isize = NPpwrd + NInfo
         IF (MLevel >= 14) WRITE(MUnit, *) "-ZOWRIT:  Store info block"
         CALL zptrec(Ifltab, INfo, isize, IPnbin(JPnbin + NPpwrd + KBainf), .TRUE.)

         !     If the permanent section of the file has changed, store it
         IF (lwperm) THEN
            nadd = 1
            IF (MLevel >= 14) WRITE(MUnit, *) "-ZOWRIT:  Update root"
            CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .TRUE.)
         END IF

         NLdata = -1
         IComp = 0
         IQual = 0
         IType = 0
         CTag = " "
         IRenam = 0
         IF (MLevel >= 12) WRITE(MUnit, 99002)
         99002 FORMAT(t8, "-----DSS---Debug: EXIT ZOWRIT")
         RETURN
      END IF
   END IF

   !     Temporary debug statements
   WRITE(MUnit, 99003) JPnbin, IHash, IPbadd
   99003 FORMAT(/" DSS Debug Information:", /"  JPNBIN:", i5, "  Hash:", i6, "  Bin Address:", i9, &
         /" INFO Block:")
   IZero = 1
   CALL zdebug(MUnit, INfo, IZero, NInfo + NPpwrd)
   WRITE(MUnit, 99004)
   99004 FORMAT(/, " Pathname Bin:")
   IZero = JPnbin
   CALL zdebug(MUnit, IPnbin, IZero, NPpwrd + KBres1)
   np = INfo(KInpat)
   CALL zerror(Ifltab, 11, "ZRDINF", 0, nadd, Cpath, Npath, ctpath, np)

END SUBROUTINE zowrit
