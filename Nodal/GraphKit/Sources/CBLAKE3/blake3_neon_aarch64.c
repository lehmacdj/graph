// SwiftPM cannot select source files by architecture, so the NEON back end
// is compiled through this file, which is empty everywhere except AArch64.
// blake3_impl.h enables BLAKE3_USE_NEON on exactly the same condition.
#if defined(__aarch64__) || defined(_M_ARM64)
#include "blake3_neon.c"
#endif
