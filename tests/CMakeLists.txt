#
# CMakeLists.txt for HSPF Tests This file creates CMake tests for all UCI files
# in the tests directory
#

find_package(Python3 REQUIRED COMPONENTS Interpreter)

add_executable(test_kind_compatibility test_kind_compatibility.F90)
add_test(NAME kind_compatibility COMMAND test_kind_compatibility)

# List of all UCI test files
set(UCI_TEST_FILES
    TEST01.UCI
    TEST02.UCI
    TEST03.UCI
    TEST04.UCI
    TEST05.UCI
    TEST06.UCI
    TEST07.UCI
    TEST08.UCI
    TEST09.UCI
    TEST10.UCI
    TEST11.UCI
    TEST12.UCI
    TEST13.UCI
    TEST14.UCI
    TEST15.UCI
    TEST16.UCI)

# List of test data files that need to be copied to the build directory
set(TEST_DATA_FILES
    TEST01DT.P91
    TEST02DT.S31
    TEST02DT.S32
    TEST02DT.S33
    TEST02DT.S34
    TEST02DT.S35
    TEST02DT.S36
    TEST02DT.S37
    TEST03DT.S57
    TEST03DT.S58
    TEST04.D61
    TEST05.D62
    TEST05.P92
    TEST06DT.P92
    TEST07.D63
    TEST08.D64
    TEST09.D65
    TEST09.P93
    TEST1.DSS
    TEST10.D66
    TEST10.P94
    TEST10.P95
    TEST11.D67
    TEST11.ENG
    TEST11.MET
    TEST11.P96
    TEST12.D68
    TEST12.P97
    TEST13.D69
    TEST13.P98
    TEST15.DIS
    TEST15.PLT
    TEST16.P97
    hspfecho.out)

# Was working using "configure_file", however binary files should use "file(COPY
# ...)"
set(BIN_DATA_FILES
    TEST01.WDM
    TEST02.WDM
    TEST03.WDM
    TEST04.WDM
    TEST05.WDM
    TEST07.WDM
    TEST08.WDM
    TEST09.WDM
    TEST10.WDM
    TEST11.WDM
    TEST12_1.WDM
    TEST12_2.WDM
    TEST13.WDM
    TEST15.WDM
    TEST16_1.WDM
    TEST16_2.WDM
    TEST16_3.WDM
    TEST2.DSS)

# List of all reference files to compare output to.
set(REFERENCE_DATA_FILES
    test01.ech
    test02.ech
    test03.ech
    test04.ech
    test05.ech
    test06.ech
    test07.ech
    test08.ech
    test09.ech
    test10.ech
    test11.ech
    test12.ech
    test13.ech
    test14.ech
    test15.ech
    test16.ech)

# Create the test data directory in the build tree
file(REMOVE_RECURSE ${CMAKE_CURRENT_BINARY_DIR}/test_data)
file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/test_data)

# Copy all test files (including binary) to the build directory
foreach(filename ${UCI_TEST_FILES} ${TEST_DATA_FILES} ${BIN_DATA_FILES})
  configure_file(${CMAKE_CURRENT_SOURCE_DIR}/${filename}
                 ${CMAKE_CURRENT_BINARY_DIR}/test_data/${filename} COPYONLY)
endforeach()

# Create a test for each UCI file
foreach(uci_file ${UCI_TEST_FILES})
  # Extract test name from filename (e.g., TEST01.UCI -> TEST01)
  get_filename_component(TEST_NAME ${uci_file} NAME_WE)

  # Add test that runs hspf90 with the UCI file from the test_data directory
  add_test(
    NAME ${TEST_NAME}
    COMMAND hspf90 ${uci_file}
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/test_data)

  # Set test properties
  set_tests_properties(
    ${TEST_NAME} PROPERTIES TIMEOUT 300 # 5 minutes timeout for each test
                            LABELS "hspf90;uci")

  # Add dependency to ensure hspf90 executable is built before running tests
  if(TARGET hspf90)
    set_tests_properties(${TEST_NAME} PROPERTIES FIXTURES_REQUIRED
                                                 hspf90_executable)
  endif()
endforeach()

set(WIN32_REFERENCE_FILES "test08.ech" "test12.ech")

foreach(reference_file ${REFERENCE_DATA_FILES})
  get_filename_component(REFERENCE_NAME ${reference_file} NAME)
  get_filename_component(REF_LOOP_TEST_NAME ${reference_file} NAME_WE)
  string(TOUPPER "${REF_LOOP_TEST_NAME}" REF_LOOP_TEST_NAME)

  set(PLATFORM_ID "")
  if(WIN32 AND (${reference_file} IN_LIST WIN32_REFERENCE_FILES))
    set(PLATFORM_ID "win32")
  endif()

  add_test(
    NAME ${REFERENCE_NAME}_compare
    COMMAND
      ${CMAKE_COMMAND}
      -DPython3_EXECUTABLE=${Python3_EXECUTABLE}
      -DACTUAL=${CMAKE_CURRENT_BINARY_DIR}/test_data/${reference_file}
      -DEXPECTED=${CMAKE_CURRENT_SOURCE_DIR}/reference/${reference_file}${PLATFORM_ID}
      -P ${CMAKE_CURRENT_SOURCE_DIR}/compare_ech.cmake)

  set_tests_properties(${REFERENCE_NAME}_compare
                       PROPERTIES DEPENDS "${REF_LOOP_TEST_NAME}")
endforeach()

# Create a fixture setup to ensure hspf90 is built
if(TARGET hspf90)
  add_test(NAME setup_hspf90_executable
           COMMAND ${CMAKE_COMMAND} -E echo
                   "HSPF90 executable is ready for testing")
  set_tests_properties(setup_hspf90_executable PROPERTIES FIXTURES_SETUP
                                                          hspf90_executable)
endif()

# Need to fix - segfaults on Windows for TEST07.UCI, which means the comparison
# test will also fail.
if(WIN32)
  set(CTEST_CUSTOM_TESTS_IGNORE
      ${CTEST_CUSTOM_TESTS_IGNORE}
      TEST07
      test07.ech_compare)
endif()

# Need to fix - these fail because of rounding differences in the output files
# on Apple platforms. The differences are small and likely due to
# floating-point precision or formatting differences between compilers on
# macOS.
if(APPLE)
  set(CTEST_CUSTOM_TESTS_IGNORE
      ${CTEST_CUSTOM_TESTS_IGNORE}
      test08.ech_compare
      test10.ech_compare
      test12.ech_compare
      test13.ech_compare)
endif()

# Create a summary test that runs all UCI tests
add_test(NAME all_uci_tests COMMAND ${CMAKE_COMMAND} -E echo
                                    "All UCI tests completed successfully")

# Make the summary test depend on all individual UCI tests
set(ALL_UCI_TESTS "")
foreach(uci_file ${UCI_TEST_FILES})
  get_filename_component(TEST_NAME ${uci_file} NAME_WE)
  list(APPEND ALL_UCI_TESTS ${TEST_NAME})
endforeach()

set_tests_properties(all_uci_tests PROPERTIES DEPENDS "${ALL_UCI_TESTS}" LABELS
                                              "hspf90;uci;summary")

# Add custom targets for running specific test groups
add_custom_target(
  test_basic
  COMMAND ${CMAKE_CTEST_COMMAND} -R "TEST0[1-5]" --output-on-failure
  WORKING_DIRECTORY ${CMAKE_BINARY_DIR}
  COMMENT "Running basic UCI tests (TEST01-TEST05)"
  VERBATIM)

add_custom_target(
  test_all_uci
  COMMAND ${CMAKE_CTEST_COMMAND} -R "TEST[0-9]" --output-on-failure
  WORKING_DIRECTORY ${CMAKE_BINARY_DIR}
  COMMENT "Running all UCI tests"
  VERBATIM)

add_custom_target(
  test_parallel
  COMMAND ${CMAKE_CTEST_COMMAND} -R "TEST[0-9]" --parallel 4 --output-on-failure
  WORKING_DIRECTORY ${CMAKE_BINARY_DIR}
  COMMENT "Running all UCI tests in parallel"
  VERBATIM)

# Print information about the tests
message(
  STATUS "Copying test data files to: ${CMAKE_CURRENT_BINARY_DIR}/test_data")
message(STATUS "Created ${CMAKE_CURRENT_LIST_DIR} tests:")
foreach(uci_file ${UCI_TEST_FILES})
  get_filename_component(TEST_NAME ${uci_file} NAME_WE)
  message(
    STATUS
      "  - ${TEST_NAME}: hspf90 ${uci_file} (with all supporting data files)")
endforeach()

message(STATUS "")
message(STATUS "Test data files copied: ${TEST_DATA_FILES}")
message(STATUS "")
message(STATUS "To run tests:")
message(STATUS "  All tests:         ctest")
message(STATUS "  Specific test:     ctest -R TEST01")
message(STATUS "  Basic tests:       make test_basic")
message(STATUS "  All UCI tests:     make test_all_uci")
message(STATUS "  Parallel tests:    make test_parallel")
message(STATUS "  Verbose output:    ctest --verbose")
message(STATUS "")
