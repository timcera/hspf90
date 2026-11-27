MODULE hec_plflag_state
   IMPLICIT NONE(TYPE, EXTERNAL)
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

END MODULE hec_plflag_state
