# Usage: cmake -DACTUAL=<file> -DEXPECTED=<file> -P compare_ech.cmake
# Compares two text files ignoring line-ending differences and trailing
# spaces/tabs on each line.
function(normalize_file path out_var)
  file(READ "${path}" contents)
  string(REPLACE "\r\n" "\n" contents "${contents}")
  string(REPLACE "\r" "\n" contents "${contents}")
  string(REGEX REPLACE "[ \t]+\n" "\n" contents "${contents}")
  string(REGEX REPLACE "[ \t]+$" "" contents "${contents}")
  set(${out_var} "${contents}" PARENT_SCOPE)
endfunction()

foreach(f ACTUAL EXPECTED)
  if(NOT EXISTS "${${f}}")
    message(FATAL_ERROR "File not found: ${${f}}")
  endif()
endforeach()

normalize_file("${ACTUAL}" actual_text)
normalize_file("${EXPECTED}" expected_text)

if(NOT actual_text STREQUAL expected_text)
  message(FATAL_ERROR "Files differ: ${ACTUAL} vs ${EXPECTED}")
endif()
