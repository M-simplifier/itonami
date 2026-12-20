# Windows distribution notices

The Windows ZIP uses GNU MP 6.3.0 through `libgmp-10.dll` from MSYS2's
MINGW64 package revision 2. The ZIP distributes GNU MP and its use in the
combined work under the GNU Lesser General Public License version 3 or
later. The Itonami code and original examples use the [MIT license](../LICENSE).
GNU MP's copyright and license texts are in `licenses/GNU-MP/` in the ZIP.
[GNU MP copying terms](https://gmplib.org/manual/Copying.html) ·
[GNU LGPL 3.0](https://spdx.org/licenses/LGPL-3.0-or-later.html)

## Replace the GNU MP DLL

You may modify GNU MP and reverse engineer the combined work to debug those
modifications. Close the CLI, keep a copy of the supplied `libgmp-10.dll`, and
replace the DLL beside `itonami.exe` with an interface-compatible Windows x64
build using the same filename. Use the GMP 6.3.0 ABI with 64-bit limbs and zero
nail bits. Put the original DLL back to restore the supplied version.

The exact corresponding source is in the ZIP at
`licenses/sources/mingw-w64-gmp-6.3.0-2.src.tar.zst`. It contains the upstream
source and signature, MSYS2 patches, and the `PKGBUILD` recipe. Extract that
archive in the MSYS2 MSYS shell with `base-devel` and the GNU MP signing key
available, then run this from the directory containing `PKGBUILD`.
[MSYS2 package building](https://www.msys2.org/wiki/Creating-Packages/) ·
[GNU MP releases and signing key](https://gmplib.org/)

```sh
MINGW_ARCH=mingw64 makepkg-mingw -s
```

The resulting MINGW64 binary package contains `mingw64/bin/libgmp-10.dll`.

## Other runtime components

- The Haskell libraries and GHC runtime are linked into `itonami.exe`.
  `BUILD-INFO.json` lists the Cabal dependency closure, with a link path to
  each notice in the ZIP. The notices in `licenses/windows/` and the libffi
  3.5.2 notice come from the GHC distribution pinned in
  [runtime.json](windows/runtime.json). [GHC 9.14.1 source](https://downloads.haskell.org/ghc/9.14.1/)
- The ZIP includes the MinGW-w64 runtime, headers, winpthreads, and LLVM
  compiler-rt notices from GHC's Windows toolchain in `licenses/GHC-toolchain/`.
  [GHC Windows toolchain](https://downloads.haskell.org/ghc/mingw/0.9/)
- The GNU MP DLL uses the MSYS2 MinGW-w64 runtime at revision
  `0605217f5d60257a53ec875e2e4ff36a3e14f825` and was built with GCC 13.2.0.
  The runtime notices and the GCC Runtime Library Exception are in
  `licenses/windows/`. The referenced GNU GPL texts are in `licenses/GNU-MP/`.
  [MinGW-w64 source](https://github.com/mirror/mingw-w64/tree/0605217f5d60257a53ec875e2e4ff36a3e14f825) ·
  [GCC Runtime Library Exception](https://github.com/gcc-mirror/gcc/blob/releases/gcc-13.2.0/COPYING.RUNTIME)

Windows provides the system DLLs listed in `BUILD-INFO.json`.

The packaging tools are adapted from [Ametsuchi](https://github.com/M-simplifier/ametsuchi)
under the MIT license. Copyright 2026 Masaya Shirasawa.
