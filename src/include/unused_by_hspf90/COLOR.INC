!     This COMMON BLOCK is used to set and retrieve screen colors.

COMMON/color/frm, frt, frl, fre, frc, frp, frd, frn, frs, bko, bke, bkd, bks, fore, back
INTEGER :: frm, frt, frl, fre, frc, frp, frd, frn, frs, bko, bke, bkd, bks, fore, back

SAVE/color/

EQUIVALENCE(colarr, frm)
INTEGER :: colarr(15)
