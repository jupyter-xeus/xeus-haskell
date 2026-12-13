include(ExternalProject)

function(fetch_and_build_microhs MICROHS_BIN MICROHS_SRC_DIR)
    set(XEUS_HASKELL_MICROHS_ROOT "" CACHE PATH "Prepared MicroHs tree with a host bin/mhs")
    if(XEUS_HASKELL_MICROHS_ROOT)
        foreach(file bin/mhs generated/base.pkg src/runtime/eval.c)
            if(NOT EXISTS "${XEUS_HASKELL_MICROHS_ROOT}/${file}")
                message(FATAL_ERROR "Missing MicroHs input: ${XEUS_HASKELL_MICROHS_ROOT}/${file}")
            endif()
        endforeach()
        add_custom_target(MicroHsProject)
        set(MICROHS_BIN "${XEUS_HASKELL_MICROHS_ROOT}/bin/mhs" PARENT_SCOPE)
        set(MICROHS_SRC_DIR "${XEUS_HASKELL_MICROHS_ROOT}" PARENT_SCOPE)
        return()
    endif()
    set(MICROHS_URL "https://github.com/augustss/MicroHs/archive/refs/tags/${XEUS_HASKELL_MICROHS_VERSION}.tar.gz")
    set(MICROHS_PREFIX "${CMAKE_BINARY_DIR}/microhs")
    if(WIN32)
      set(MICROHS_MAKE "nmake")
      set(MICROHS_MAKEFILE "Makefile.windows")
      set(MICROHS_SUFFIX ".exe")
    else()
      set(MICROHS_MAKE "make")
      set(MICROHS_MAKEFILE "Makefile")
      set(MICROHS_SUFFIX "")
    endif()

    if(EMSCRIPTEN)
      set(HOST_ENV "EMSCRIPTEN=1" "CC=gcc" "CXX=g++" "LD=ld")
    else()
      set(HOST_ENV "EMSCRIPTEN=0")
    endif()

    ExternalProject_Add(MicroHsProject
        URL ${MICROHS_URL}
        URL_HASH SHA256=eb7126145ca84c59b32733e19fd55483b01f09d2347fe32e5a864884421e8d53
        DOWNLOAD_EXTRACT_TIMESTAMP TRUE
        BUILD_IN_SOURCE TRUE
        PREFIX ${MICROHS_PREFIX}
        CONFIGURE_COMMAND ""
        BUILD_COMMAND ${CMAKE_COMMAND} -E env ${HOST_ENV} ${MICROHS_MAKE} -f ${MICROHS_MAKEFILE}
        INSTALL_COMMAND ""
    )

    ExternalProject_Get_Property(MicroHsProject SOURCE_DIR)
    if(NOT EMSCRIPTEN)
        install(
          DIRECTORY "${SOURCE_DIR}/"
          DESTINATION "${CMAKE_INSTALL_PREFIX}/share/microhs"
          PATTERN ".github" EXCLUDE
          PATTERN ".gitattributes" EXCLUDE
          PATTERN ".gitignore" EXCLUDE
          PATTERN ".gitmodules" EXCLUDE
          PATTERN "lib/gmp" EXCLUDE
        )
    endif()
    set(MICROHS_SRC_DIR ${SOURCE_DIR} PARENT_SCOPE)
    set(MICROHS_BIN "${SOURCE_DIR}/bin/mhs${MICROHS_SUFFIX}" PARENT_SCOPE)
endfunction()

function(build_and_install_libmhs MICROHS_BIN MICROHS_SRC_DIR)
    set(OUTPUT_HEADER "${CMAKE_CURRENT_BINARY_DIR}/Repl_stub.h")
    set(REPL_LHS_DEPS
        "${XHASKELL_COMMON_DIR}/haskell/Notebook.hs"
        "${XHASKELL_MICROHS_DIR}/haskell/Repl.lhs"
        "${XHASKELL_MICROHS_DIR}/haskell/Repl/Analysis.lhs"
        "${XHASKELL_MICROHS_DIR}/haskell/Repl/Compiler.lhs"
        "${XHASKELL_MICROHS_DIR}/haskell/Repl/Context.lhs"
        "${XHASKELL_MICROHS_DIR}/haskell/Repl/Error.lhs"
        "${XHASKELL_MICROHS_DIR}/haskell/Repl/Executor.lhs"
        "${XHASKELL_MICROHS_DIR}/haskell/Repl/Utils.lhs"
    )
    set(REPL_C "${CMAKE_CURRENT_BINARY_DIR}/Repl.c")
    set(EVAL_C "${MICROHS_SRC_DIR}/src/runtime/eval.c")
    set(REPL_O "${CMAKE_CURRENT_BINARY_DIR}/Repl.o")
    set(EVAL_O "${CMAKE_CURRENT_BINARY_DIR}/eval.o")

    if(WIN32)
      set(MICROHS_OS_RUNTIME_DIR "${MICROHS_SRC_DIR}/src/runtime/windows")
    else()
      set(MICROHS_OS_RUNTIME_DIR "${MICROHS_SRC_DIR}/src/runtime/unix")
    endif()

    add_custom_command(
        OUTPUT ${REPL_C} ${OUTPUT_HEADER}
        DEPENDS MicroHsProject ${REPL_LHS_DEPS}
        COMMAND ${CMAKE_COMMAND} -E env
                "MHSDIR=${MICROHS_SRC_DIR}"
                ${MICROHS_BIN}
                -c
                --embed-packages "${MICROHS_SRC_DIR}/generated/base.pkg"
                -i${MICROHS_SRC_DIR}/mhs
                -i${MICROHS_SRC_DIR}/src
                -i${MICROHS_SRC_DIR}/lib
                -i${XHASKELL_COMMON_DIR}/haskell
                -i${XHASKELL_MICROHS_DIR}/haskell
                Repl
                -o Repl.c
        WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
        COMMENT "Generating Repl.c and Repl_stub.h using MicroHs"
        VERBATIM
    )

    add_library(repl_obj OBJECT ${REPL_C})
    add_dependencies(repl_obj MicroHsProject)
    target_include_directories(repl_obj PRIVATE
      ${MICROHS_SRC_DIR}/src/runtime
      ${MICROHS_OS_RUNTIME_DIR}
      ${CMAKE_BINARY_DIR}
    )
    target_compile_definitions(repl_obj PRIVATE __MHS__)
    if(EMSCRIPTEN)
        target_compile_options(repl_obj PRIVATE -fPIC -fwasm-exceptions)
    endif()

    add_library(eval_obj OBJECT ${EVAL_C})
    set_source_files_properties(${EVAL_C} PROPERTIES GENERATED TRUE)
    add_dependencies(eval_obj MicroHsProject)
    target_include_directories(eval_obj PRIVATE
      ${MICROHS_SRC_DIR}/src/runtime
      ${MICROHS_OS_RUNTIME_DIR}
      ${CMAKE_BINARY_DIR}
    )
    target_compile_definitions(eval_obj PRIVATE __MHS__)
    if(EMSCRIPTEN)
        # eval.c implements MicroHs exceptions with setjmp/longjmp. Compile it
        # with the same Wasm exception model as the final xeus executable.
        target_compile_options(eval_obj PRIVATE -fPIC -fwasm-exceptions)
    endif()

    add_library(mhs_obj STATIC
        $<TARGET_OBJECTS:repl_obj>
        $<TARGET_OBJECTS:eval_obj>
    )
    add_dependencies(mhs_obj MicroHsProject)
    set(MHS_INCLUDE_DIR ${CMAKE_CURRENT_BINARY_DIR} PARENT_SCOPE)
    set(MHS_OBJ mhs_obj PARENT_SCOPE)
endfunction()
