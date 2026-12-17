# Get the GIT version as Major.Minor.Patch[-<hash>[-DIRTY]]
#
# This file is used in two ways:
#
#   - include(GitVersion) defines git_version() and git_version_header()
#   - cmake -DGIT_DIR=... -DIN=... -DOUT=... -DCMAKE_BUILD_TYPE=...
#           -P GitVersion.cmake
#     (re)generates OUT from IN.  This is run as part of each build such
#     that the `version_git` flag follows commits without re-running
#     cmake.  configure_file() only writes OUT if its content changes,
#     so this does not cause recompilation if the version is unchanged.

set(GIT_VERSION_SCRIPT "${CMAKE_CURRENT_LIST_FILE}")

function(git_version var dir)
  find_program(GIT git)
  if(GIT)
    execute_process(COMMAND ${GIT}
		    -C "${dir}"
		    describe --match "V*"
		    RESULT_VARIABLE git_rc
		    OUTPUT_VARIABLE git_out
		    OUTPUT_STRIP_TRAILING_WHITESPACE
		    ERROR_QUIET)
    if(git_rc EQUAL 0)
      string(REGEX REPLACE "^V" "" gitv "${git_out}")

      execute_process(COMMAND ${GIT}
		      -C "${dir}"
		      diff --quiet
		      RESULT_VARIABLE git_diff_rc
		      ERROR_QUIET)
      if(git_diff_rc EQUAL 1)
        set(gitv "${gitv}-DIRTY")
      endif()
      set(${var} "${gitv}" PARENT_SCOPE)
    endif()
  endif()
endfunction()

function(git_version_header dir in out)
  git_version(GIT_VERSION "${dir}")
  configure_file("${in}" "${out}")
endfunction()

if(CMAKE_SCRIPT_MODE_FILE)
  git_version_header("${GIT_DIR}" "${IN}" "${OUT}")
endif()
