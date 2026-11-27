MODULE hspf_screen_color_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PUBLIC :: frm, frt, frl, fre, frc, frp, frd, frn, frs, bko, bke, bkd, bks, fore, back
   INTEGER, PUBLIC :: colarr(15)
   EQUIVALENCE(colarr, frm)
END MODULE hspf_screen_color_state
