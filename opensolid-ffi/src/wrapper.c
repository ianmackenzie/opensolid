#include <stdlib.h>

// Get the definitions of RtsConfig etc.;
// we need the IWYU ("include-what-you-use") pragma
// since RtsConfig etc. are actually defined in RtsAPI.h
// (so clangd things we should #include that instead),
// but including Rts.h is the documented approach
// (see https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/ffi.html#using-own-main)
// and it also brings in some #defines that are needed by RtsAPI.h anyways
#include "Rts.h" // IWYU pragma: keep

// Called from client libraries to initialize the Haskell runtime
void
opensolid_init() {
  // Set up RTS options
  RtsConfig rtsConfig = defaultRtsConfig;
  // Ignore GHCRTS environment variable
  rtsConfig.rts_opts_enabled = RtsOptsIgnoreAll;
  rtsConfig.rts_opts =
    // Allow using multiple OS threads
    "-N "
    // Disable idle GC (since host may not be idle even if the Haskell runtime is)
    "-I0 "
    // Don't catch Ctrl-C etc. (let host runtime handle that)
    "--install-signal-handlers=no "
    // Don't catch segfaults etc. on Windows (let host runtime handle that)
    "--install-seh-handlers=no "
#if defined(_WIN32)
    // Don't generate crash dumps on Windows
    // (since crash dump generation requires SEH handlers, disabled above)
    "--generate-crash-dumps=no "
#endif
    ;
  int argc = 1;
  char* argv[] = {"opensolid-ffi", NULL};
  char** pargv = argv;
  hs_init_ghc(&argc, &pargv, rtsConfig);
}

// Called from client libraries to dynamically allocate memory,
// e.g. for marshalling lists;
// this should ensure that code on the Haskell side
// can safely free objects allocated on the client library side
// since both should be calling the same implementations of malloc and free
void*
opensolid_malloc(size_t bytes) {
  return malloc(bytes);
}

// Called from client libraries to free dynamically allocated memory
void
opensolid_free(void* ptr) {
  free(ptr);
}
