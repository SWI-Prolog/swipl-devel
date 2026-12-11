set(CMAKE_POLICY_DEFAULT_CMP0074 NEW)
set(CMAKE_POLICY_DEFAULT_CMP0075 NEW)
set(CMAKE_POLICY_DEFAULT_CMP0079 NEW)
set(CMAKE_POLICY_DEFAULT_CMP0091 NEW)
set(CMAKE_POLICY_DEFAULT_CMP0177 NEW)

cmake_minimum_required(VERSION 3.10)
project(SWI-Prolog)

if(CMAKE_BINARY_DIR STREQUAL CMAKE_CURRENT_SOURCE_DIR)
  message(FATAL_ERROR
	  " Can not build in the source directory.\n"
	  " Please create a subdirectory and build in that directory.  E.g.\n"
	  "     mkdir build\n"
	  "     cd build\n"
	  "     cmake [option ...] ..")
endif()

set(CMAKE_MODULE_PATH ${CMAKE_MODULE_PATH} "${CMAKE_CURRENT_SOURCE_DIR}/cmake")

# While GCC is good at optimization large   functions, MSVC is bad at it
# and using VMI functions more then   doubles the performance. For Clang
# the picture is less clear. The difference  is small, with a slight win
# on either depending on  CPU  and   workload.  Using  Emscripten (WASM)
# however, using a switch produces the fastest and smallest binary.  This
# also holds for tail-calling VMI functions (WASM_TAIL_CALL), which are
# 20-60% slower than the switch in V8 and SpiderMonkey once the code is
# compiled by the optimizing tier (32% for Emscripten 7.0.4 and Node 24).
# See src/wasm/README.md.
#
# If the compiler supports musttail (Clang >= 13, GCC >= 15), the VMI
# functions call each other using guaranteed tail calls (VMI_TAILCALL in
# src/pl-incl.h).  With GCC 16 this is 3% faster than a single function
# using computed goto, mostly due to fewer instruction cache misses.  See
# doc/tabling/tailcall-vm.md.

if(EMSCRIPTEN)
  option(WASM_TAIL_CALL
	 "Use -mtail-call (VMI functions use tail calls)"
	 OFF)
  set(DEFAULT_VMI_FUNCTIONS ${WASM_TAIL_CALL})
  set(O_LABEL_ADDRESSES OFF)
elseif(MSVC OR
       CMAKE_C_COMPILER_ID STREQUAL Clang OR
       CMAKE_C_COMPILER_ID STREQUAL AppleClang)
  set(DEFAULT_VMI_FUNCTIONS ON)
elseif(CMAKE_C_COMPILER_ID STREQUAL GNU)
  include(CheckCSourceCompiles)
# Mimic the VM: an indirect call through the code and five arguments,
# the last one modified.  Some targets accept musttail but cannot
# compile such calls: ppc64le (no indirect sibling calls) and s390x
# (the fifth argument is in the callee-saved r6).  See #1553.
  check_c_source_compiles("
#if !defined(__has_attribute) || !__has_attribute(musttail)
#error no musttail
#endif
#if __has_attribute(preserve_none)
#define CC __attribute__((preserve_none))
#else
#define CC
#endif
typedef void *Code;
typedef CC Code (*vmi_f)(void *ld, Code *pc, void *fr, void *regs, char *argp);
static __attribute__((noinline)) CC Code
helper(void *ld, Code *pc, void *fr, void *regs, char *argp)
{ if ( !*pc ) return pc;
  __attribute__((musttail)) return ((vmi_f)*pc)(ld, pc+1, fr, regs, argp+8);
}
static __attribute__((noinline)) CC Code
instr(void *ld, Code *pc, void *fr, void *regs, char *argp)
{ if ( !*pc ) return pc;
  __attribute__((musttail)) return helper(ld, pc, fr, regs, argp+8);
}
int main(void)
{ char args[64];
  Code code[] = { (Code)instr, (Code)instr, 0 };
  return instr(0, code, 0, 0, args) != &code[2];
}" HAVE_C_MUSTTAIL)
  if(HAVE_C_MUSTTAIL)
    set(DEFAULT_VMI_FUNCTIONS ON)
  else()
    set(DEFAULT_VMI_FUNCTIONS OFF)
  endif()
else()
  set(DEFAULT_VMI_FUNCTIONS OFF)
endif()

if(APPLE)
# tcmalloc breaks setlocale() on MacOS 12 (Monterey)
  set(DEFAULT_USE_TCMALLOC OFF)
elseif(CMAKE_BUILD_TYPE STREQUAL "Sanitize")
# tcmalloc interposes malloc/free and clashes with the sanitizer runtime,
# causing crashes when third-party libraries (e.g. GLib) free memory that
# was allocated through the sanitizer.
  set(DEFAULT_USE_TCMALLOC OFF)
else()
  set(DEFAULT_USE_TCMALLOC ON)
endif()

if(EMSCRIPTEN)
  set(DEFAULT_EPILOG OFF)
  set(DEFAULT_CCACHE OFF)
else()
  set(DEFAULT_EPILOG ON)
  set(DEFAULT_CCACHE ON)
endif()

if(WIN32)
  set(DEFAULT_SWIPL_INSTALL_AS_LINK OFF)
else()
  set(DEFAULT_SWIPL_INSTALL_AS_LINK ON)
endif()

option(MULTI_THREADED
       "Enable multiple Prolog threads"
       ON)
option(ENGINES
       "Enable multiple Prolog engines"
       ON)
option(VMI_FUNCTIONS
       "Create a function for each VM instruction"
       ${DEFAULT_VMI_FUNCTIONS})
# WASM: fused instructions make the VM slower and larger (see
# src/wasm/README.md)
if(EMSCRIPTEN)
  set(DEFAULT_VMI_FUSE_LEVEL 0)
else()
  set(DEFAULT_VMI_FUSE_LEVEL max)
endif()
set(VMI_FUSE_LEVEL ${DEFAULT_VMI_FUSE_LEVEL} CACHE STRING
    "Fused VM instructions: 0 (none, smallest VM) ... max (fastest VM)")
set(SWIPL_PACKAGE_RELEASE 1 CACHE STRING
    "Package release, as in swipl-<version>-<release>.<arch>.exe")
option(USE_SIGNALS
       "Enable signal handling"
       ON)
option(USE_GMP
       "Use GNU MP Bignum library (LGPL)"
       ON)
option(USE_CRMATH
       "Use correctly rounded CORE_MATH elementary functions"
       OFF)
option(USE_TCMALLOC
       "Use Google tcmalloc instead of default malloc"
       ${DEFAULT_USE_TCMALLOC})
option(SWIPL_SHARED_LIB
       "Put kernel in a shared library"
       ON)
option(SWIPL_SO_VERSIONS
       "Set the version properties of libswipl"
       ON)
option(SWIPL_VERSIONED_DIR
       "Install into a versioned directory"
       OFF)
option(SWIPL_INSTALL_IN_LIB
       "Install library in ${CMAKE_INSTALL_PREFIX}/lib"
       OFF)
option(SWIPL_INSTALL_IN_SHARE
       "Install docs in ${CMAKE_INSTALL_PREFIX}/share/swipl"
       OFF)
option(SWIPL_INSTALL_AS_LINK
       "Install public binaries using a symlink"
       ${DEFAULT_SWIPL_INSTALL_AS_LINK})
option(SWIPL_M32
       "Build 32-bit version on 64-bit Linux using multilib and gcc -m32"
       OFF)
option(INSTALL_DOCUMENTATION
       "Install the HTML documentation files"
       ON)
option(BUILD_PDF_DOCUMENTATION
       "Build the PDF manuals from source"
       OFF)
option(CHANGELOG
       "Install machine readable predicate changelog support"
       OFF)
option(MACOS_UNIVERSAL_BINARY
       "Build a universal binary for x86_64 and arm64"
       OFF)
option(BUILD_MACOS_BUNDLE
       "Install for a MacOS bundle (SWI-Prolog.app)"
       OFF)
option(BUILD_MACOS_FRAMEWORK
       "Install libswipl as a macOS .framework bundle"
       ${BUILD_MACOS_BUNDLE})
option(BUILD_TESTING
       "Build test files and setup for ctest"
       ON)
option(SKIP_SSL_TESTS
       "Skip the SSL tests"
       OFF)
option(BUILD_SWIPL_LD
       "Create the swipl-ld utility"
       ON)
option(INSTALL_TESTS
       "Install script and files needed to run tests of the final installation"
       OFF)
option(INSTALL_QLF
       "Build and install .qlf files for all libraries"
       ON)
option(INSTALL_PROLOG_SRC
       "Install the Prolog sources (.pl files)"
       ON)
option(GCOV
       "Compile for coverage analysis using gcov (gcc)"
       OFF)
option(STATIC_EXTENSIONS
       "Add foreign extensions statically"
       OFF)
option(CCACHE
       "Use ccache when available"
       ${DEFAULT_CCACHE})
option(VALIDATE_API
       "Add runtime argument checks for PL_*() functions"
       ON)
if(MULTI_THREADED)
option(EPILOG
       "Configure Prolog for using the XPCE Epilog interface"
       ${DEFAULT_EPILOG})
else()
set(EPILOG OFF)
endif()
option(WASM_EXCEPTIONS
       "Use -fwasm-exceptions -sSUPPORT_LONGJMP=wasm"
       OFF)

set(JNIDIR ""
    CACHE STRING "Directory for linking Java JNI components")

if(NOT SWIPL_SHARED_LIB)
  set(CMAKE_ENABLE_EXPORTS ON)
endif()

set(CMAKE_C_STANDARD 11)

include(Utils)
include(BuildType)
include(DSym)
include(Version)
include(PGO)
include(Locations)
include(Ports)
include(LocationsPostPorts)
include(InstallSource)
include(QLF)
include(PackageSelection)
include(Dependencies)
include(DocDepends)
include(RuntimeDependencies)

if(GMP_FOUND)
  set(USE_LIBBF_DEFAULT OFF)
else()
  set(USE_LIBBF_DEFAULT ON)
endif()

option(USE_LIBBF
       "Use LibBF for bignums (MIT)"
       ${USE_LIBBF_DEFAULT})

# Verbosity
set(CMAKE_INSTALL_MESSAGE NEVER)

if(CCACHE)
  find_program(PROG_CCACHE ccache)
  if(PROG_CCACHE)
    set_property(GLOBAL PROPERTY RULE_LAUNCH_COMPILE ${PROG_CCACHE})
    set_property(GLOBAL PROPERTY RULE_LAUNCH_LINK ${PROG_CCACHE})
  endif(PROG_CCACHE)
endif(CCACHE)

if(NOT SWIPL_PKG_NAME)
  if(SWIPL_INSTALL_DIR STREQUAL "swi-prolog")
    set(SWIPL_PKG_NAME ${SWIPL_INSTALL_DIR})
  else()
    set(SWIPL_PKG_NAME "swipl")
  endif()
endif()

if(MSVC)
  add_compile_options(/W3)
else()
  add_compile_options(-Wall)
endif()

# on ARM, backtrace() requires -funwind-tables. See
# https://stackoverflow.com/questions/24700150/on-raspberry-pi-backtrace-returns-0-frames
# We must do this at the toplevel to ensure all packages use this as well.
if( (CMAKE_COMPILER_IS_GNUCC OR CMAKE_C_COMPILER_ID STREQUAL Clang) AND
    CMAKE_SYSTEM_PROCESSOR MATCHES "arm")
  include(CheckFunctionExists)
  check_function_exists(backtrace HAVE_BACKTRACE)
  if(HAVE_BACKTRACE)
    add_compile_options(-funwind-tables)
  endif()
endif()

if(SWIPL_M32)
  include(cross/linux_i386)
endif()

if(BUILD_TESTING)
  enable_testing()
endif()

# Configuration we need everywhere
if(MULTI_THREADED)
  if(NOT TARGET Threads::Threads)
    if(MSVC AND NOT ENV{CONDA_BUILD})
      find_package(PThreads4W)
    endif()
    if(TARGET PThreads4W::PThreads4W)
      add_library(Threads::Threads ALIAS PThreads4W::PThreads4W)
      set(CMAKE_USE_PTHREADS_INIT ON)
    else()
      if(WIN32 AND NOT MINGW)
	set(THREADS_USE_PTHREADS_WIN32 TRUE)
      else()
	set(THREADS_PREFER_PTHREAD_FLAG TRUE)
      endif()
      find_package(Threads)
    endif()
  endif()
endif()

include(TestLargeFiles)
OPJ_TEST_LARGE_FILES(HAVE_LARGE_FILES)

set(CMAKE_INSTALL_DEFAULT_COMPONENT_NAME "Core_system")

# Add the core Prolog system
add_subdirectory(src)
install(FILES LICENSE README.md DESTINATION ${SWIPL_INSTALL_PREFIX})

if(INSTALL_DOCUMENTATION)
  include(Documentation)
  set(CMAKE_INSTALL_DEFAULT_COMPONENT_NAME Documentation)

  add_custom_target(
      doc ALL
      COMMENT "Build the documentation")

  add_custom_target(
      doc.html
      COMMENT "Build HTML documentation")

  add_dependencies(doc doc.html)

  add_custom_command(
      OUTPUT ${MAN_INDEX}
      COMMAND ${PROG_SWIPL} -f none --no-packs --home=${SWIPL_BUILD_HOME}
			    -g "use_module(library(pldoc/man_index))"
	                    -g save_man_index -t halt
      DEPENDS swipl core doc.html
      ${SWIPL_RUN_JOB_POOL}
      VERBATIM)
  add_custom_target(
      man_index
      DEPENDS ${MAN_INDEX})
  add_dependencies(doc man_index)
  install(FILES ${MAN_INDEX} DESTINATION ${SWIPL_INSTALL_DOC})

  if(BUILD_PDF_DOCUMENTATION)
    add_custom_target(
	doc.pdf
	COMMENT "Build PDF documentation")
    add_dependencies(doc doc.pdf)
  endif()

  add_subdirectory(man)
  install(FILES packages/index.html
	  DESTINATION ${SWIPL_INSTALL_DOC}/packages)
endif(INSTALL_DOCUMENTATION)

################################################################
# Testing

set(SWIPL_TEST_DIRS unprotected core_lang core_text db attvar debug tabling
    library compile charset eclipse clp GC save files transaction
    xsb/basic_tests xsb/ai_tests xsb/ptq xsb/neg_tests xsb/delay_tests
    xsb/wfs_tests xsb/table_tests xsb/incremental_tests xsb/nonmt_tests
    xsb/sub_tests xsb/attv_tests)
if(MULTI_THREADED)
  list(APPEND SWIPL_TEST_DIRS thread thread_wait signals)
endif()
if(ENGINES)
  list(APPEND SWIPL_TEST_DIRS engines)
endif()
if(O_BIGNUM)
  list(APPEND SWIPL_TEST_DIRS rational)
endif()

add_test(NAME swipl:abi-version
	 COMMAND ${PROG_SWIPL} --abi-version)
add_test(NAME swipl:basic
	 COMMAND ${PROG_SWIPL} -f none --no-packs --on-error=status
	 -q ${CMAKE_CURRENT_SOURCE_DIR}/tests/test.pl --no-subdirs)
foreach(test ${SWIPL_TEST_DIRS})
  add_test(NAME swipl:${test}
	   COMMAND ${PROG_SWIPL} -f none --no-packs --on-error=status
	   -q ${CMAKE_CURRENT_SOURCE_DIR}/tests/test.pl --no-core ${test})
endforeach()

# Some source files are copied between packages because the packages
# cannot share code otherwise.  The copies must be identical.  Each
# element is <name>:<file>:<file>, relative to packages/.

set(SWIPL_SHARED_SOURCES
    win_cmdline:clib/win_cmdline.c:xpce/src/msw/win_cmdline.c)
foreach(shared ${SWIPL_SHARED_SOURCES})
  string(REPLACE ":" ";" shared "${shared}")
  list(GET shared 0 name)
  list(GET shared 1 file1)
  list(GET shared 2 file2)
  set(file1 ${CMAKE_CURRENT_SOURCE_DIR}/packages/${file1})
  set(file2 ${CMAKE_CURRENT_SOURCE_DIR}/packages/${file2})
  if(EXISTS ${file1} AND EXISTS ${file2})
    add_test(NAME swipl:shared:${name}
	     COMMAND ${CMAKE_COMMAND} -E compare_files ${file1} ${file2})
  endif()
endforeach()

# Install a prolog script to run tests on target device
# in which ctest is not available
if(INSTALL_TESTS)
  set(INSTALL_TESTS_DIR ${SWIPL_INSTALL_PREFIX}/test)
  set(PKGS_SRC_DIR ${CMAKE_CURRENT_SOURCE_DIR}/packages)
  set(INSTALL_TESTS_DB ${CMAKE_BINARY_DIR}/cmake_pkg_tests.db)

# Use a function to scope CMAKE_INSTALL_DEFAULT_COMPONENT_NAME
function(install_tests)
  set(CMAKE_INSTALL_DEFAULT_COMPONENT_NAME Tests)
  install(DIRECTORY   ${CMAKE_CURRENT_SOURCE_DIR}/tests/
          DESTINATION ${INSTALL_TESTS_DIR}
	  PATTERN "*~" EXCLUDE)
  #Move test db to installation
  install(FILES       ${INSTALL_TESTS_DB}
	  DESTINATION ${INSTALL_TESTS_DIR})
  file(REMOVE ${INSTALL_TESTS_DB})
endfunction()

install_tests()
endif(INSTALL_TESTS)

# Add the packages
if(STATIC_EXTENSIONS)
  set_property(GLOBAL PROPERTY static_extension_libs)
endif()
foreach(package ${SWIPL_PACKAGE_LIST})
  swipl_package_component(${package}
			  CMAKE_INSTALL_DEFAULT_COMPONENT_NAME)
  add_subdirectory(packages/${package})
endforeach(package)
if(STATIC_EXTENSIONS)
  get_property(extlibs GLOBAL PROPERTY static_extension_libs)
  include(StaticPackages)
  write_static_extensions(${CMAKE_BINARY_DIR}/src/static_packages.h ${extlibs})
endif()

# Check for environment variables that may cause the build to fail
include(CheckEnv)

# Configure and install desktop integration files.
include(Desktop)

# Install all (DLL) dependencies
install_target_runtime_dependencies()

# MUST be the last add_subdirectory: this subdir's cmake_install.cmake
# is included after every other subdir's, so its install(CODE) runs
# the macOS bundle-fixup script after all foreign extensions are in
# place.  CMake groups top-level install commands ahead of subdir
# includes, so a bare install(CODE) here would run too early.
add_subdirectory(cmake/macos_app_fixup)

# Packaging
include(Pack)
