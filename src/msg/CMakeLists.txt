# Out of source builds are a little problematic with wdimex I need the *.seq
# files in their subdirectories.
file(
  GLOB_RECURSE seqfiles CONFIGURE_DEPENDS
  RELATIVE "${CMAKE_CURRENT_SOURCE_DIR}"
  "*.SEQ" "*.seq")
set(SEQ_SOURCES)
foreach(seqfile ${seqfiles})
  message(${seqfile})
  configure_file(${CMAKE_CURRENT_SOURCE_DIR}/${seqfile}
                 ${CMAKE_CURRENT_BINARY_DIR}/${seqfile} COPYONLY)
  list(APPEND SEQ_SOURCES "${CMAKE_CURRENT_SOURCE_DIR}/${seqfile}")
endforeach()

# Find wdimex which will be somewhere available to the build process.
set(WDIMEXLOCATION $<TARGET_FILE:wdimex>)

message(status ${WDIMEXLOCATION})

# Create each WDM in turn for the *.in files using wdimex.
foreach(infile IN ITEMS message hspfmsg)
  set(WDM_FILE "${CMAKE_CURRENT_BINARY_DIR}/${infile}.wdm")
  set(INPUT_FILE "${CMAKE_CURRENT_SOURCE_DIR}/${infile}.in")
  add_custom_command(
    OUTPUT "${WDM_FILE}"
    COMMENT "Creating the ${infile} file with ${WDIMEXLOCATION}."
    COMMAND ${CMAKE_COMMAND} -E rm -f "${WDM_FILE}"
    COMMAND ${WDIMEXLOCATION} < "${INPUT_FILE}"
    DEPENDS wdimex "${INPUT_FILE}" ${SEQ_SOURCES}
    WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
    VERBATIM)
  add_custom_target(
    ${infile} ALL
    DEPENDS "${WDM_FILE}"
    COMMENT "Creating the ${infile} file with ${WDIMEXLOCATION}.")
  install(FILES "${WDM_FILE}" DESTINATION share/hspf90)
endforeach()

add_custom_command(
  TARGET message POST_BUILD
  COMMAND ${CMAKE_COMMAND} -E copy_if_different
          "${CMAKE_CURRENT_BINARY_DIR}/message.wdm"
          "${CMAKE_BINARY_DIR}/bin/message.wdm"
)
add_custom_command(
  TARGET hspfmsg POST_BUILD
  COMMAND ${CMAKE_COMMAND} -E copy_if_different
          "${CMAKE_CURRENT_BINARY_DIR}/hspfmsg.wdm"
          "${CMAKE_BINARY_DIR}/bin/hspfmsg.wdm"
)
