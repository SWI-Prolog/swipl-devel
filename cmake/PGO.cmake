################
# PGO (profile guided optimization)

if(CMAKE_ARGC AND CMAKE_ARGV2 MATCHES "PGO.cmake")
  # Script mode, run as ``/path/to/cmake -P /path/to/PGO.cmake subcommand [args...]''
  if(CMAKE_ARGV3 STREQUAL write-timestamp-header)
    # cmake -P PGO.cmake write-timestamp-header PGO_HEADER_FILE [PGO_OUTPUT_FILE]
    set(PGO_HEADER_FILE "${CMAKE_ARGV4}")
    set(PGO_OUTPUT_FILE "${CMAKE_ARGV5}")
    if(PGO_OUTPUT_FILE)
      file(TIMESTAMP "${PGO_OUTPUT_FILE}" PGO_GEN_TIMESTAMP)
    endif()
    configure_file("${CMAKE_CURRENT_LIST_DIR}/pgo-timestamp.h.in" "${PGO_HEADER_FILE}" ESCAPE_QUOTES)
  elseif(CMAKE_ARGV3 STREQUAL remove-pgc)
    # cmake -P PGO.cmake remove-pgc DLL-OR-EXE
    # Remove the counts MSVC instrumented binaries write next to themselves
    string(REGEX REPLACE "\\.[^./]*$" "" PGO_BASE "${CMAKE_ARGV4}")
    file(GLOB PGC_FILES "${PGO_BASE}!*.pgc")
    if(PGC_FILES)
      file(REMOVE ${PGC_FILES})
    endif()
  else()
    message(FATAL_ERROR "PGO subcommand ${CMAKE_ARGV3} not recognized")
  endif()
  return()
endif()

set(PGO_SCRIPT ${CMAKE_CURRENT_LIST_FILE})

set(PGO_PROGRAM ${CMAKE_SOURCE_DIR}/bench/run.pl
    CACHE STRING
    "Program to use for Profile Guided Optimization")

set(PGO_SWIPL_OPTIONS -f none --no-packs --no-threads -O
    CACHE STRING
    "Prolog options for PGO run")

set(PGO_PROGRAM_OPTIONS --speedup=10
    CACHE STRING
    "Options to give to the benchmark script")

set(PGO_DIR ${CMAKE_BINARY_DIR}/PGO-data
    CACHE PATH
    "Directory to store PGO data in")

function(prepare_pgo_target t is_generate)
  # This function is a no-op by default, but may be overridden
  # by compiler-specific code in configure_pgo()
endfunction()

macro(configure_pgo pgo_tag)
  set(PGO_TAG ${pgo_tag})
  if(PGO_TAG)
    message(STATUS "PGO: configuring instrumented build")
    set(PGO_SUFFIX "-${PGO_TAG}")
    # Re-run the current CMakeLists to pull in all the same target definitions
    # The variable PGO_SUFFIX will be set, append all targets with it
    include(${CMAKE_CURRENT_SOURCE_DIR}/CMakeLists.txt)

    set(PGO_RUN_STAMP ${PGO_DIR}/pgo-run.stamp)
    add_custom_command(OUTPUT ${PGO_RUN_STAMP}
          COMMAND ${CMAKE_COMMAND} -E remove_directory "${PGO_DIR}"
          COMMAND ${CMAKE_COMMAND} -E make_directory "${PGO_DIR}"
          COMMENT "Collecting profile data..."
          USES_TERMINAL
          VERBATIM)
  endif()

  # Set compiler-specific PGO parameters
  if(CMAKE_C_COMPILER_ID MATCHES "Clang")
    set(PGO_OUTPUT_FILE     ${PGO_DIR}/swipl.profdata)
    # Clang PGO value-profiles indirect calls.  VMI dispatch makes those
    # calls with many successor targets.  The default of one counter per
    # site exhausts the static vnode pool during bench/run.pl, so hot
    # sites lose their successor lists.  24 matches the runtime cap on
    # values tracked per site.  Keep -mllvm off the link line.
    set(PGO_GENERATE_FLAGS -fprofile-generate=${PGO_DIR}
                           -mllvm -vp-counters-per-site=24)
    set(PGO_GENERATE_LINK_FLAGS -fprofile-generate=${PGO_DIR})
    set(PGO_USE_FLAGS      -fprofile-use=${PGO_OUTPUT_FILE})
    get_filename_component(CMAKE_C_COMPILER_DIR ${CMAKE_C_COMPILER} DIRECTORY)
    set(PROFDATA_NAMES llvm-profdata)
    get_filename_component(CMAKE_C_COMPILER_NAME ${CMAKE_C_COMPILER} NAME_WE)
    if(CMAKE_C_COMPILER_NAME MATCHES "-[0-9]+$")
      string(REGEX MATCH "-[0-9]+$" LLVM_VERSION_SUFFIX "${CMAKE_C_COMPILER_NAME}")
      list(APPEND PROFDATA_NAMES "llvm-profdata${LLVM_VERSION_SUFFIX}")
    endif()
    find_program(LLVM_PROFDATA NAMES ${PROFDATA_NAMES}
             HINTS ${CMAKE_C_COMPILER_DIR})
    add_custom_command(OUTPUT ${PGO_OUTPUT_FILE}
          DEPENDS ${PGO_RUN_STAMP}
          COMMAND ${LLVM_PROFDATA} merge -output=${PGO_OUTPUT_FILE} ${PGO_DIR}/*.profraw)
  elseif(MSVC)
    set(PGO_GENERATE_FLAGS /GL)
    set(PGO_GENERATE_LINK_FLAGS /LTCG /GENPROFILE)
    set(PGO_USE_FLAGS /GL)
    set(PGO_USE_LINK_FLAGS /LTCG /USEPROFILE)
    if(PGO_TAG)
      set(PGO_OUTPUT_FILE ${PGO_RUN_STAMP})
      # The profile is stored next to and named after the instrumented
      # binary.  Tell the linker, as it is not named after the target.
      set(PGO_USE_LINK_FLAGS /LTCG)
      function(prepare_pgo_target t is_generate)
	get_target_property(type ${t} TYPE)
	if(NOT type STREQUAL "OBJECT_LIBRARY")
	  if(is_generate)
	    add_custom_command(TARGET ${t} POST_BUILD
		  COMMAND ${CMAKE_COMMAND} -P ${PGO_SCRIPT}
			  remove-pgc $<TARGET_FILE:${t}>
		  VERBATIM)
	  else()
	    set(instr $<TARGET_FILE_DIR:${t}${PGO_SUFFIX}>)
	    string(APPEND instr
		   /$<TARGET_FILE_BASE_NAME:${t}${PGO_SUFFIX}>.pgd)
	    target_link_options(${t} PRIVATE /USEPROFILE:PGD=${instr})
	  endif()
	endif()
      endfunction()
    endif()
  else()
    set(PGO_CFLAGS_EXTRA   -Wno-maybe-uninitialized "-fprofile-dir=${PGO_DIR}")
    set(PGO_GENERATE_FLAGS -fprofile-generate ${PGO_CFLAGS_EXTRA})
    # With VMI_FUNCTIONS and musttail, GCC finds the profile of most VMI
    # functions not flow-consistent and refuses it.  -fprofile-correction
    # smooths the profile.
    set(PGO_USE_FLAGS      -fprofile-use -fprofile-correction
                           ${PGO_CFLAGS_EXTRA})
    if(PGO_TAG)
      set(PGO_OUTPUT_FILE ${PGO_RUN_STAMP})
      function(prepare_pgo_target t is_generate)
        # GCC identifies static functions by keying them on the path that the
        # *object* file is compiled to, rather than the path of the source file.
        # The wrapper here allows Ninja to pass the -o location in the instrumentation
        # directory, as it expects (and requires, to support building the same library
        # twice from the same build file), but the wrapper translates it to a -o
        # location in the NON-instrumented directory and, assuming the compilation
        # is successful, moves the object file to its final resting place afterwards.
        set(PGO_COMPILER_LAUNCHER ${PROG_WRAPGCC} ${PGO_SUFFIX})
        if(is_generate)
          set_target_properties(${t} PROPERTIES C_COMPILER_LAUNCHER "${PGO_COMPILER_LAUNCHER}")
          add_dependencies(${t} ${TARGET_WRAPGCC})
        endif()
      endfunction()
    endif(PGO_TAG)
  endif()

  set(PGO_HEADER_FILE ${CMAKE_CURRENT_BINARY_DIR}/pgo-timestamp.h)
  add_custom_command(OUTPUT ${PGO_HEADER_FILE}
          DEPENDS ${PGO_OUTPUT_FILE}
          COMMAND ${CMAKE_COMMAND} -P ${PGO_SCRIPT} write-timestamp-header ${PGO_HEADER_FILE} ${PGO_OUTPUT_FILE}
          VERBATIM)
  if(MSVC)
    set(PGO_USE_FLAGS ${PGO_USE_FLAGS} "/FI${PGO_HEADER_FILE}")
  else()
    set(PGO_USE_FLAGS ${PGO_USE_FLAGS} -include "${PGO_HEADER_FILE}")
  endif()
  add_custom_target(pgo_data DEPENDS ${PGO_HEADER_FILE})

  # Default link flags to CFLAGS
  if(NOT PGO_GENERATE_LINK_FLAGS)
    set(PGO_GENERATE_LINK_FLAGS ${PGO_GENERATE_FLAGS})
  endif()
  if(NOT PGO_USE_LINK_FLAGS)
    set(PGO_USE_LINK_FLAGS ${PGO_LINK_FLAGS})
  endif()
endmacro()

function(generate_pgo_data) # generate_pgo_data(targets...)
  string(REPLACE ";" " " gen_flags "${PGO_GENERATE_LINK_FLAGS}")
  foreach(t IN LISTS ARGV)
    set(tinstr "${t}${PGO_SUFFIX}")
    target_compile_options(${tinstr} PRIVATE ${PGO_GENERATE_FLAGS})
    if(${CMAKE_VERSION} VERSION_GREATER 3.12)
      target_link_options(${tinstr} PRIVATE ${PGO_GENERATE_LINK_FLAGS})
    else()
      set_target_properties(${tinstr} PROPERTIES LINK_FLAGS "${gen_flags}")
    endif()
    prepare_pgo_target(${tinstr} true)
  endforeach()
endfunction()

function(add_pgo_dependency) # add_pgo_dependency(targets...)
  add_dependencies(pgo_data ${ARGN})
endfunction()

function(run_pgo_program exec_target) # run_pgo_program(exec_target [args...])
  if(CMAKE_CROSSCOMPILING AND CMAKE_CROSSCOMPILING_EMULATOR)
    set(executable ${CMAKE_CROSSCOMPILING_EMULATOR} $<TARGET_FILE:${exec_target}${PGO_SUFFIX}>)
  else()
    set(executable "${exec_target}${PGO_SUFFIX}")
  endif()
  add_custom_command(OUTPUT ${PGO_RUN_STAMP} APPEND
        DEPENDS "${exec_target}${PGO_SUFFIX}"
        COMMAND ${executable} ${ARGN})
  # if we rebuild the binary, we have to clear the pgo data
  add_custom_command(TARGET "${exec_target}${PGO_SUFFIX}"
        POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E remove_directory ${PGO_DIR}
        COMMENT "Clearing PGO data..."
        VERBATIM)
endfunction()

function(use_pgo_data) # use_pgo_data(targets...)
  if(PGO_RUN_STAMP)
    add_custom_command(OUTPUT ${PGO_RUN_STAMP} APPEND
          COMMAND ${CMAKE_COMMAND} -E touch ${PGO_RUN_STAMP})
  endif()
  string(REPLACE ";" " " use_flags "${PGO_USE_LINK_FLAGS}")
  foreach(t IN LISTS ARGV)
    target_compile_options(${t} PRIVATE ${PGO_USE_FLAGS})
    if(${CMAKE_VERSION} VERSION_GREATER 3.12)
      target_link_options(${t} PRIVATE ${PGO_USE_LINK_FLAGS})
    else()
      set_target_properties(${t} PROPERTIES LINK_FLAGS "${use_flags}")
    endif()
    add_dependencies(${t} pgo_data)
    prepare_pgo_target(${t} false)
  endforeach()
endfunction()
