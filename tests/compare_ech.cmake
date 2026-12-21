execute_process(
  COMMAND
    "${Python3_EXECUTABLE}" "${CMAKE_CURRENT_LIST_DIR}/compare_ech.py"
    "${ACTUAL}" "${EXPECTED}"
  RESULT_VARIABLE result)

if(NOT result EQUAL 0)
  message(FATAL_ERROR "Echo comparison failed")
endif()
