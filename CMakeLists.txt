#
# CMakeLists.txt This file is part of HSPF90.
#
# ---------------------------------------------------------------------#
# CMake minimum version                                                #
# ---------------------------------------------------------------------#
cmake_minimum_required(VERSION 3.23)

file(STRINGS "VERSION" HSPF90_VERSION)

set(CMAKE_Fortran_COMPILER gfortran)

project(
  hspf90
  VERSION ${HSPF90_VERSION}
  DESCRIPTION "Hydrologic Simulation Program - Fortran"
  LANGUAGES Fortran)

# ---------------------------------------------------------------------#
# Build directory check                                                #
# ---------------------------------------------------------------------#
if(${CMAKE_SOURCE_DIR} STREQUAL ${CMAKE_BINARY_DIR})
  message(FATAL_ERROR "Libraries cannot be build in the source directory.")
endif()

enable_language(Fortran)

# Workaround for Ninja + Fortran module scanning on network paths Network paths
# cause JSON file corruption in cmake_ninja_dyndep Disable automatic Fortran
# module dependency tracking
if(MSYSTEM OR WIN32)
  # On Windows/MinGW, disable Fortran module scanning which causes dyndep
  # failures
  set(CMAKE_Fortran_MODDIR_FLAG "")
  set(CMAKE_Fortran_SUBMODULE_SEP "")
endif()

set(BUILD_SHARED_LIBS ON) # Default to shared

set(CMAKE_Fortran_FORMAT FREE)

# ---------------------------------------------------------------------#
# Include subdirectories                                               #
# ---------------------------------------------------------------------#

# Add our local modules to the module path
set(CMAKE_MODULE_PATH "${CMAKE_SOURCE_DIR}/cmake/Modules")

include(${CMAKE_MODULE_PATH}/FortranEnvironment.cmake)

file(GLOB list_of_mod_files "${CMAKE_Fortran_MODULE_DIRECTORY}/include/*.mod")

set_property(DIRECTORY PROPERTY ADDITIONAL_MAKE_CLEAN_FILES
                                ${list_of_mod_files})

# Output a list of compilation commands for source files (useful for on-the-fly
# syntax checking)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

# Optional documentation generation
option(BUILD_DOCS "Build documentation" OFF)

# Optional testing
option(BUILD_TESTING "Build tests" OFF)

include(${CMAKE_MODULE_PATH}/abspath.cmake)

# ##############################################################################
# Define the actual files and folders that make up the build
# ##############################################################################

include(GNUInstallDirs)

set(CMAKE_INSTALL_LIBDIR lib)

# Cross-platform install directories On Windows: DLLs go to bin/ so executables
# can find them On Unix: Libraries go to lib/, executables to bin/
if(WIN32)
  set(INSTALL_LIBDIR bin) # DLLs in bin/
  set(INSTALL_BINDIR bin) # Executables in bin/
else()
  set(INSTALL_LIBDIR ${CMAKE_INSTALL_LIBDIR}) # Unix: lib/
  set(INSTALL_BINDIR ${CMAKE_INSTALL_BINDIR}) # Unix: bin/
endif()

# Define the name of the unit test binary
set(LIBDIR ${CMAKE_INSTALL_FULL_LIBDIR}/${PROJECT_NAME})
set(INCDIR ${CMAKE_INSTALL_FULL_INCLUDEDIR}/${PROJECT_NAME})

if(BUILD_TESTING)
  # Add the source for the unit tests
  enable_testing()
  add_subdirectory(${CMAKE_SOURCE_DIR}/tests)
endif()

# Build the documentation
add_subdirectory(docs)

# Export this project for use by others
set(INSTALL_CONFIGDIR ${CMAKE_INSTALL_LIBDIR}/cmake/${PROJECT_NAME})

include(CMakePackageConfigHelpers)
write_basic_package_version_file(
  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
  VERSION ${HSPF90_VERSION}
  COMPATIBILITY SameMajorVersion)

configure_package_config_file(
  ${CMAKE_CURRENT_LIST_DIR}/cmake/${PROJECT_NAME}Config.cmake.in
  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
  INSTALL_DESTINATION ${INSTALL_CONFIGDIR}
  PATH_VARS INSTALL_CONFIGDIR)

# Install the config and configversion files
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
              ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
        DESTINATION ${INSTALL_CONFIGDIR})

# Install the documentation
install(
  DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/docs/
  DESTINATION ${CMAKE_INSTALL_DOCDIR}
  OPTIONAL MESSAGE_NEVER)

set(CONDA_PREFIX "$ENV{CONDA_PREFIX}")

if(CMAKE_INSTALL_PREFIX_INITIALIZED_TO_DEFAULT)
  set_property(CACHE CMAKE_INSTALL_PREFIX PROPERTY VALUE ${CONDA_PREFIX})
endif()

# Fix Windows backslash issues in CMAKE_INSTALL_PREFIX CMake string parsing
# breaks on Windows paths with backslashes (e.g., \U is invalid escape)
string(REPLACE "\\" "/" CMAKE_INSTALL_PREFIX "${CMAKE_INSTALL_PREFIX}")

# ---------------------------------------------------------------#
# Compile HSPF90 library                                         #
# ---------------------------------------------------------------#
add_subdirectory(src/hspf90)

# ---------------------------------------------------------------#
# Compile utility programs                                       #
# ---------------------------------------------------------------#
add_subdirectory(src/utils)

# ---------------------------------------------------------------#
# Include message code and create message files                  #
# ---------------------------------------------------------------#
add_subdirectory(src/msg)
