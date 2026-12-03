MODULE hec_plflag_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   LOGICAL :: lrun, lmacro, lmenu, lminus, lecho, lexpan, lfile, lfun, lclean, &
         llearn, lcmd, llog, lbecho, ltobig, lscn, lkblin, lmov, lpmt, &
         lauto, lvscn, liscn, lpauz, lteach

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA LRun, LMacro, LMenu, LMinus, LKblin/5*.FALSE./

   DATA LEcho, LLog/.FALSE., .FALSE./

   DATA LPauz, LTeach/2*.FALSE./

   DATA LExpan, LFile, LFun, LClean, LLearn, LCmd, LScn/7*.FALSE./

   DATA LBecho/.FALSE./

   DATA LMov/.TRUE./

   DATA LPmt/.TRUE./

   DATA LAuto/.FALSE./

   PUBLIC :: &
         lmacro, lmenu, lminus, lecho, lfun, lclean, llearn, lcmd, llog, lbecho, ltobig, lscn, &
         lkblin, lmov, lpmt, lauto, lvscn, liscn, lpauz, lteach
END MODULE hec_plflag_state
