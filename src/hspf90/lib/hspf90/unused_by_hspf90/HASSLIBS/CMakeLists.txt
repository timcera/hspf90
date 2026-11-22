set(SRCS
    NOXGKS.F90
    # HASS_DUM.FOR # perfectly fine qfclos in AIDE/QTFILE.FOR
    HASS_ENT.F90)

abspath("${SRCS}" NSRCS)

set(HASSLIBS_SRCS
    "${NSRCS}"
    PARENT_SCOPE)
