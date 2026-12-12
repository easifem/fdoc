# fdoc: Markdown documentation for modern Fortran.
#
# Build and install:
#
#   cmake -S . -B build/cmake -DCMAKE_INSTALL_PREFIX=<prefix>
#   cmake --build build/cmake
#   cmake --install build/cmake
#
# fdoc needs only a Fortran compiler with OpenMP. fformat and fregex are in
# src/vendor, so nothing is fetched.

cmake_minimum_required(VERSION 3.20.0 FATAL_ERROR)

project(
  fdoc
  VERSION 0.1.3
  DESCRIPTION "Markdown documentation for modern Fortran"
  HOMEPAGE_URL "https://github.com/easifem/fdoc"
  LANGUAGES Fortran)

if("${CMAKE_CURRENT_SOURCE_DIR}" STREQUAL "${CMAKE_CURRENT_BINARY_DIR}")
  message(
    FATAL_ERROR
      "[ERROR] :: Build directory and source directory cannot be the same.")
endif()

include(GNUInstallDirs)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE
      Release
      CACHE STRING "Build type" FORCE)
endif()
message(STATUS "[INFO] :: Build type: ${CMAKE_BUILD_TYPE}")
message(STATUS "[INFO] :: Fortran compiler: ${CMAKE_Fortran_COMPILER_ID} "
               "${CMAKE_Fortran_COMPILER_VERSION}")

set(CMAKE_Fortran_MODULE_DIRECTORY
    ${CMAKE_CURRENT_BINARY_DIR}/${CMAKE_INSTALL_INCLUDEDIR})
set(CMAKE_ARCHIVE_OUTPUT_DIRECTORY
    ${CMAKE_CURRENT_BINARY_DIR}/${CMAKE_INSTALL_LIBDIR})
set(CMAKE_RUNTIME_OUTPUT_DIRECTORY
    ${CMAKE_CURRENT_BINARY_DIR}/${CMAKE_INSTALL_BINDIR})

set(INSTALL_BINDIR
    ${CMAKE_INSTALL_BINDIR}
    CACHE PATH "Installation location of the fdoc program")

find_package(OpenMP REQUIRED COMPONENTS Fortran)

# Compiler flags
if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  set(FORTRAN_FLAGS "-ffree-form" "-fimplicit-none"
                    "-Werror=implicit-interface")
  set(FORTRAN_FLAGS_RELEASE "-O3" "-funroll-loops")
  set(FORTRAN_FLAGS_DEBUG "-O0" "-g" "-fbacktrace" "-fcheck=all" "-Wall"
                          "-Wextra" "-Wno-conversion")
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "Intel")
  set(FORTRAN_FLAGS "-free" "-implicitnone")
  set(FORTRAN_FLAGS_RELEASE "-O3")
  set(FORTRAN_FLAGS_DEBUG "-O0" "-g" "-traceback" "-check" "all")
else()
  message(WARNING "[WARNING] :: No flags are known for the Fortran compiler "
                  "${CMAKE_Fortran_COMPILER_ID}; using its defaults.")
endif()

# fdoc's own sources
set(FDOC_SOURCES
    src/fdoc.f90
    src/fdoc_buffer.f90
    src/fdoc_cli.f90
    src/fdoc_decl.f90
    src/fdoc_docs.f90
    src/fdoc_fypp.f90
    src/fdoc_highlight.f90
    src/fdoc_input.f90
    src/fdoc_intrinsics.f90
    src/fdoc_links.f90
    src/fdoc_markdown.f90
    src/fdoc_model.f90
    src/fdoc_pages.f90
    src/fdoc_parser.f90
    src/fdoc_progress.f90
    src/fdoc_project.f90
    src/fdoc_project_file.f90
    src/fdoc_settings.f90
    src/fdoc_shell.f90
    src/fdoc_site.f90
    src/fdoc_site_markdown.f90
    src/fdoc_urls.f90
    src/fdoc_util.f90)

# Copied from fformat and fregex: see src/vendor/README.md
set(VENDOR_SOURCES
    src/vendor/fformat/ffmt_constructs.f90
    src/vendor/fformat/ffmt_directives.f90
    src/vendor/fformat/ffmt_fs.f90
    src/vendor/fformat/ffmt_io.f90
    src/vendor/fformat/ffmt_lexer.f90
    src/vendor/fformat/ffmt_source.f90
    src/vendor/fformat/ffmt_statements.f90
    src/vendor/fformat/ffmt_strings.f90
    src/vendor/fformat/ffmt_structure.f90
    src/vendor/fformat/ffmt_tokens.f90
    src/vendor/fformat/ffmt_walk.f90
    src/vendor/fregex/fregex.f90
    src/vendor/fregex/fregex_charset.f90
    src/vendor/fregex/fregex_compiler.f90
    src/vendor/fregex/fregex_match.f90
    src/vendor/fregex/fregex_parser.f90
    src/vendor/fregex/fregex_program.f90
    src/vendor/fregex/fregex_string.f90
    src/vendor/fregex/fregex_template.f90
    src/vendor/fregex/fregex_vm.f90)

# The library holds everything but the main program, so that tests can link to
# it. It is not installed.
add_library(fdoc_lib STATIC ${FDOC_SOURCES} ${VENDOR_SOURCES})
set_target_properties(fdoc_lib PROPERTIES OUTPUT_NAME fdoc)
target_include_directories(
  fdoc_lib PUBLIC $<BUILD_INTERFACE:${CMAKE_Fortran_MODULE_DIRECTORY}>)
target_link_libraries(fdoc_lib PUBLIC OpenMP::OpenMP_Fortran)

add_executable(fdoc app/main.f90)
target_link_libraries(fdoc PRIVATE fdoc_lib)

foreach(target fdoc_lib fdoc)
  target_compile_options(
    ${target}
    PRIVATE ${FORTRAN_FLAGS} "$<$<CONFIG:Debug>:${FORTRAN_FLAGS_DEBUG}>"
            "$<$<CONFIG:Release>:${FORTRAN_FLAGS_RELEASE}>")
endforeach()

install(TARGETS fdoc RUNTIME DESTINATION ${INSTALL_BINDIR})
