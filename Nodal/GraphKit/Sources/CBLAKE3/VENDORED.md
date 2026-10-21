# Vendored BLAKE3

Unmodified files from the official BLAKE3 C implementation, release `1.8.7` (https://github.com/BLAKE3-team/BLAKE3, directory `c/`; tarball sha256 `c6782a28842b1c0478524ac06a4f2ede784038ee298d6e2162c0b089c4306a3c`): `blake3.c`, `blake3_dispatch.c`, `blake3_portable.c`, `blake3_neon.c`, `blake3_impl.h`, `include/blake3.h`.

Only the portable and NEON back ends are included; `Package.swift` defines `BLAKE3_NO_SSE2`, `BLAKE3_NO_SSE41`, `BLAKE3_NO_AVX2` and `BLAKE3_NO_AVX512` so x86 builds use the portable code. `blake3_neon_aarch64.c` (not upstream) compiles `blake3_neon.c` only on AArch64.

BLAKE3 is licensed under any of CC0 1.0, Apache 2.0, or Apache 2.0 with LLVM exceptions; the license texts are `LICENSE_CC0`, `LICENSE_A2` and `LICENSE_A2LLVM`.

To update, replace the listed files with those of a newer release and run `swift test`, which checks the official test vectors (`Tests/GraphStoreTests/Resources/blake3_test_vectors.json`, copied from the same release).
