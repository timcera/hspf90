!scnmod
SUBROUTINE f90_scndbg(Lev)
   USE scenmod, ONLY: &
         m_setdbg
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lev
   !
   ! End of declarations
   !
   !        DLL_EXPORT F90_SCNDBG

   CALL m_setdbg(Lev)

END SUBROUTINE f90_scndbg


SUBROUTINE f90_spiph(Hin, Hout)
   USE scenmod, ONLY: &
         m_spiph
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Hin
   INTEGER, INTENT(IN) :: Hout
   !
   ! End of declarations
   !
   ! HIN is handle to pipe sending input to the fort applic
   ! HOUT is handle to pipe sending output from the fort applic
   !        dll_export F90_SPIPH

   CALL m_spiph(Hin, Hout)

END SUBROUTINE f90_spiph


SUBROUTINE f90_actscn(Mkfils, Wdmfl, Msgfl, Retcod, Cscen)
   USE scenmod, ONLY: &
         m_actscn
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mkfils
   INTEGER, INTENT(IN), DIMENSION(4) :: Wdmfl
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(OUT) :: Retcod
   CHARACTER(*), INTENT(IN) :: Cscen
   !
   ! End of declarations
   !
   !       activate scenario
   !        DLL_EXPORT F90_ACTSCN

   CALL m_actscn(Mkfils, Cscen, Wdmfl, Msgfl, Retcod)
   WRITE(99, *) "wdmfl", Wdmfl(1), Wdmfl(2), Wdmfl(3), Wdmfl(4)

END SUBROUTINE f90_actscn


!scnmod
SUBROUTINE f90_simscn(Retcod)
   USE scenmod, ONLY: &
         m_simscn
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !
   !       simulate scenario
   !        DLL_EXPORT F90_SIMSCN

   CALL m_simscn(Retcod)

END SUBROUTINE f90_simscn


!hspf:hringen
SUBROUTINE f90_globlk_xx(Sdatim, Edatim, Outlev, Spout, Runfg, Emfg, Info)
   USE scenmod, ONLY: &
         m_globlk
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(OUT), DIMENSION(5) :: Edatim
   INTEGER, INTENT(OUT) :: Outlev
   INTEGER, INTENT(OUT) :: Spout
   INTEGER, INTENT(OUT) :: Runfg
   INTEGER, INTENT(OUT) :: Emfg
   INTEGER, INTENT(OUT), DIMENSION(80) :: Info
   !
   ! Local variable declarations
   !
   INTEGER :: ihmfg
   !
   ! End of declarations
   !
   !       get info from global block
   !        DLL_EXPORT F90_GLOBLK_XX

   CALL m_globlk(Sdatim, Edatim, Outlev, Spout, Runfg, Emfg, ihmfg, Info)

END SUBROUTINE f90_globlk_xx


!hspf:hringen
SUBROUTINE f90_gloprmi(Ival, Parmname)
   USE scenmod, ONLY: &
         m_globlk
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ival
   CHARACTER(*), INTENT(IN) :: Parmname
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(5) :: edatim, sdatim
   INTEGER :: emfg, ihmfg, outlev, runfg, spout
   INTEGER, DIMENSION(80) :: info
   !
   ! End of declarations
   !
   !       get a single integer parameter value from global block
   !        DLL_EXPORT F90_GLOPRMI

   CALL m_globlk(sdatim, edatim, outlev, spout, runfg, emfg, ihmfg, info)

   IF (Parmname == "IHMFG") THEN
      Ival = ihmfg
   ELSE
      Ival = -999
   END IF

END SUBROUTINE f90_gloprmi


!newaqt:scnutl
SUBROUTINE f90_putglo(Sdatim, Edatim, Outlev, Spout, Runfg, Emfg, Info)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Runfg
   INTEGER, INTENT(IN) :: Emfg
   CHARACTER(*), INTENT(IN) :: Info
   !
   ! Local variable declarations
   !
   INTEGER :: resmfg
   CHARACTER(80) :: rninfo
   EXTERNAL putglo
   !
   ! End of declarations
   !
   !       put info to global block

   !        DLL_EXPORT F90_PUTGLO

   resmfg = 0
   rninfo = Info
   CALL putglo(Sdatim, Edatim, Outlev, Spout, resmfg, Runfg, Emfg, rninfo)

END SUBROUTINE f90_putglo


!newaqt:scnutl
SUBROUTINE f90_gtnxkw_xx(Init, Id, Ikwd, Kwdfg, Contfg, Retid)
   USE scenmod, ONLY: &
         m_gtnxkw
   IMPLICIT NONE(TYPE, EXTERNAL)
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
   ! End of declarations
   !
   !       get next keyword and check for keyword's existance in uci file
   !        DLL_EXPORT F90_GTNXKW_XX

   CALL m_gtnxkw(Init, Id, Ikwd, Kwdfg, Contfg, Retid)

END SUBROUTINE f90_gtnxkw_xx


!newaqt:scnutl
SUBROUTINE f90_xblock_xx(Blkno, Init, Retkey, Cbuff, Retcod)
   USE scenmod, ONLY: &
         m_xblock
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Blkno
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(OUT) :: Retkey
   INTEGER, INTENT(OUT), DIMENSION(80) :: Cbuff
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !
   !       return one line of selected block
   !        DLL_EXPORT F90_XBLOCK_XX

   CALL m_xblock(Blkno, Init, Retkey, Cbuff, Retcod)

END SUBROUTINE f90_xblock_xx


!newaqt:scnutl
SUBROUTINE f90_xblockex_xx(Blkno, Init, Retkey, Cbuff, Rectyp, Retcod)
   USE scenmod, ONLY: &
         m_xblockex
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Blkno
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(INOUT) :: Retkey
   INTEGER, INTENT(OUT), DIMENSION(80) :: Cbuff
   INTEGER, INTENT(OUT) :: Rectyp
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !
   !       return one line of selected block
   !        DLL_EXPORT F90_XBLOCKEX_XX

   CALL m_xblockex(Blkno, Init, Retkey, Cbuff, Rectyp, Retcod)

END SUBROUTINE f90_xblockex_xx


!newaqt:scnutl
SUBROUTINE f90_xtable_xx(Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Cbuff, Retcod)
   USE scenmod, ONLY: &
         m_xtable
   IMPLICIT NONE(TYPE, EXTERNAL)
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
   INTEGER, INTENT(OUT), DIMENSION(80) :: Cbuff
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !
   !       return one line of selected table
   !        DLL_EXPORT F90_XTABLE_XX

   CALL m_xtable(Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Cbuff, Retcod)

END SUBROUTINE f90_xtable_xx


!newaqt:scnutl
SUBROUTINE f90_xtableex_xx(Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Cbuff, Rectyp, &
      & Retcod)
   USE scenmod, ONLY: &
         m_xtableex
   IMPLICIT NONE(TYPE, EXTERNAL)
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
   INTEGER, INTENT(OUT), DIMENSION(80) :: Cbuff
   INTEGER, INTENT(OUT) :: Rectyp
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !
   !       return one line of selected table
   !        DLL_EXPORT F90_XTABLEEX_XX

   CALL m_xtableex(Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Cbuff, Rectyp, Retcod)

END SUBROUTINE f90_xtableex_xx


!newaqt:scnutl
SUBROUTINE f90_xtinfo_xx(Omcode, Tabno, Uunits, Chkest, Lnflds, Lscol, Lflen, Ilftyp, Lapos, &
      & Limin, Limax, Lidef, Lrmin, Lrmax, Lrdef, Lnmhdr, Ihdrbuf, Ifdnam, Isect, &
      & Irept, Retcod)
   USE scenmod, ONLY: &
         m_xtinfo
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Omcode
   INTEGER, INTENT(IN) :: Tabno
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
   ! End of declarations
   !
   !       return info about specified table
   !        DLL_EXPORT F90_XTINFO_XX

   CALL m_xtinfo(Omcode, Tabno, Uunits, Chkest, Lnflds, Lscol, Lflen, Ilftyp, Lapos, Limin, Limax, &
         & Lidef, Lrmin, Lrmax, Lrdef, Lnmhdr, Ihdrbuf, Ifdnam, Isect, Irept, Retcod)

   IF (Omcode == 8) THEN
      !special handling for external targets
      Lflen(15) = 4
      Lflen(16) = 4
      Lscol(16) = 77
   END IF

END SUBROUTINE f90_xtinfo_xx


!newaqt:ztwdmf
SUBROUTINE f90_wmsgtw_xx(Id, Iwinam)
   USE scenmod, ONLY: &
         m_wmsgtw
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(OUT), DIMENSION(*) :: Iwinam
   !
   ! End of declarations
   !
   !       returns window name
   !        DLL_EXPORT F90_WMSGTW_XX

   CALL m_wmsgtw(Id, Iwinam)

END SUBROUTINE f90_wmsgtw_xx


!newaqt:ztwdmf
SUBROUTINE f90_wmsgth(Ghelp, Fhelp)
   USE scenmod, ONLY: &
         m_wmsgth
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ghelp
   INTEGER, INTENT(OUT), DIMENSION(64) :: Fhelp
   !
   ! End of declarations
   !
   !       returns help pointers
   !        DLL_EXPORT F90_WMSGTH

   CALL m_wmsgth(Ghelp, Fhelp)

END SUBROUTINE f90_wmsgth


!newaqt:scnutl
SUBROUTINE f90_delscn(Cscen)
   USE scenmod, ONLY: &
         m_delscn
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cscen
   !
   ! End of declarations
   !
   !       delete specified scenario
   !        DLL_EXPORT F90_DELSCN

   CALL m_delscn(Cscen)

END SUBROUTINE f90_delscn


!newaqt:scnutl
SUBROUTINE f90_copscn(Dsnid, Relabs, Cascen, Cnscen)
   USE scenmod, ONLY: &
         m_copscn
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnid
   INTEGER, INTENT(IN) :: Relabs
   CHARACTER(*), INTENT(IN) :: Cascen
   CHARACTER(*), INTENT(IN) :: Cnscen
   !
   ! End of declarations
   !
   !       copy specified scenario
   !        DLL_EXPORT F90_COPSCN

   CALL m_copscn(Dsnid, Relabs, Cascen, Cnscen)

END SUBROUTINE f90_copscn


!newaqt:scnutl
SUBROUTINE f90_newfil(Cascen, Cnscen)
   USE scenmod, ONLY: &
         m_newfil
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cascen
   CHARACTER(*), INTENT(IN) :: Cnscen
   !
   ! End of declarations
   !
   !       change files block for new scenario
   !        DLL_EXPORT F90_NEWFIL

   CALL m_newfil(Cascen, Cnscen)

END SUBROUTINE f90_newfil


!newaqt:scnutl
SUBROUTINE f90_newdsn(Wdmid, Odsn, Ndsn)
   USE scenmod, ONLY: &
         m_newdsn
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmid
   INTEGER, INTENT(IN) :: Odsn
   INTEGER, INTENT(IN) :: Ndsn
   !
   ! End of declarations
   !
   !       change dsn in ext targets block for new scenario
   !        DLL_EXPORT F90_NEWDSN

   CALL m_newdsn(Wdmid, Odsn, Ndsn)

END SUBROUTINE f90_newdsn


!newaqt:scnutl
SUBROUTINE f90_ucisav
   USE scenmod, ONLY: &
         m_ucisav
   IMPLICIT NONE(TYPE, EXTERNAL)
   !       Write out a UCI file to disk
   !        DLL_EXPORT F90_UCISAV

   CALL m_ucisav

END SUBROUTINE f90_ucisav


!hspf:hiouci
SUBROUTINE f90_repuci(Key, Ucibf)
   USE scenmod, ONLY: &
         m_repuci
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Key
   CHARACTER(*), INTENT(IN) :: Ucibf
   !
   ! End of declarations
   !
   !       replace a UCI line, no change to assoc info
   !        DLL_EXPORT F90_REPUCI

   CALL m_repuci(Key, Ucibf)

END SUBROUTINE f90_repuci


!hspf:hiouci
SUBROUTINE f90_deluci(Key)
   USE scenmod, ONLY: &
         m_deluci
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Key
   !
   ! End of declarations
   !
   !       delete a UCI line and assoc info
   !        DLL_EXPORT F90_DELUCI

   CALL m_deluci(Key)

END SUBROUTINE f90_deluci


!hspf:hiouci
SUBROUTINE f90_putuci(Key, Type, Ucibf)
   USE scenmod, ONLY: &
         m_putuci
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Key
   INTEGER, INTENT(IN) :: Type
   CHARACTER(*), INTENT(IN) :: Ucibf
   !
   ! End of declarations
   !
   !       Save a UCI line and assoc info
   !        DLL_EXPORT F90_PUTUCI

   CALL m_putuci(Key, Type, Ucibf)

END SUBROUTINE f90_putuci


!newaqt:hget
SUBROUTINE f90_hgeti(Itmnam, Idno, Ival)
   USE scenmod, ONLY: &
         m_hgeti
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(OUT) :: Ival
   !
   ! End of declarations
   !
   !       get one integer item from hspf card image data structure
   !        DLL_EXPORT F90_HGETI

   CALL m_hgeti(Itmnam, Idno, Ival)

END SUBROUTINE f90_hgeti


!newaqt:hget
SUBROUTINE f90_hgetc_xx(Itmnam, Idno, Ictxt)
   USE scenmod, ONLY: &
         m_hgetc
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ictxt
   !
   ! End of declarations
   !
   !       get one character item from hspf card image data structure
   !        DLL_EXPORT F90_HGETC_XX

   CALL m_hgetc(Itmnam, Idno, Ictxt)

END SUBROUTINE f90_hgetc_xx


!newaqt:hget
SUBROUTINE f90_hputc(Itmnam, Idno, Ctxt)
   USE scenmod, ONLY: &
         m_hputc
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN) :: Idno
   CHARACTER(*), INTENT(IN) :: Ctxt
   !
   ! End of declarations
   !
   !       put one character item to hspf card image data structure
   !        DLL_EXPORT F90_HPUTC

   CALL m_hputc(Itmnam, Idno, Ctxt)

END SUBROUTINE f90_hputc


!newaqt:ucibat
SUBROUTINE f90_gtins_xx(Init, Idno, Rorb, Ictxt, Rarea)
   USE scenmod, ONLY: &
         m_gtins
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Rorb
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ictxt
   REAL, INTENT(OUT) :: Rarea
   !
   ! End of declarations
   !
   !       get an input segment into this reach or bmprac from schematic block
   !        DLL_EXPORT F90_GTINS_XX

   CALL m_gtins(Init, Idno, Rorb, Ictxt, Rarea)

END SUBROUTINE f90_gtins_xx


!newaqt:ucibat
SUBROUTINE f90_pbmpar(Cin, Inid, Rarea, Cout, Outid, Retcod)
   USE scenmod, ONLY: &
         m_pbmpar
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cin
   INTEGER, INTENT(IN) :: Inid
   REAL, INTENT(IN) :: Rarea
   CHARACTER(*), INTENT(IN) :: Cout
   INTEGER, INTENT(IN) :: Outid
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !
   !       put bmp info to uci file in memory schematic and opn seq block
   !        DLL_EXPORT F90_PBMPAR

   CALL m_pbmpar(Cin, Inid, Rarea, Cout, Outid, Retcod)

END SUBROUTINE f90_pbmpar


!newaqt:ucibat
SUBROUTINE f90_delbmp(Bmpid)
   USE scenmod, ONLY: &
         m_delbmp
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Bmpid
   !
   ! End of declarations
   !
   !       delete a bmp
   !        DLL_EXPORT F90_DELBMP

   CALL m_delbmp(Bmpid)

END SUBROUTINE f90_delbmp


SUBROUTINE f90_msgunit(Msgfl)
   USE scenmod, ONLY: &
         m_msgunit
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Msgfl
   !
   ! End of declarations
   !
   !       send message file unit number to module
   !        DLL_EXPORT F90_MSGUNIT

   CALL m_msgunit(Msgfl)

END SUBROUTINE f90_msgunit


SUBROUTINE f90_filsta(Msg)
   USE scenmod, ONLY: &
         m_filsta
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Msg
   !
   ! End of declarations
   !
   !        dll_export F90_FILSTA

   CALL m_filsta(Msg)

END SUBROUTINE f90_filsta


SUBROUTINE f90_set_driver(Integ_flag, Integ_timestep, Integ_filename)
   USE scenmod, ONLY: &
         m_set_driver
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Integ_flag
   REAL, INTENT(IN) :: Integ_timestep
   CHARACTER(*), INTENT(IN) :: Integ_filename
   !
   ! End of declarations
   !
   !        DLL_EXPORT F90_SET_DRIVER

   CALL m_set_driver(Integ_flag, Integ_timestep, Integ_filename)

END SUBROUTINE f90_set_driver
