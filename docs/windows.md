# Itonami on Windows

Extract the Windows x64 ZIP into a folder on Windows 10 or 11. Open
`index.html` in a browser to use the studio offline and `character.html`
to open the character workbench. From PowerShell in the extracted folder,
use the CLI to see the installed version and commands.

```powershell
.\itonami.exe --version
.\itonami.exe --help
```

Keep `libgmp-10.dll` next to `itonami.exe`. The ZIP includes the examples and
both project READMEs. See the [Itonami README](../README.md) for a walkthrough.

## Build the ZIP from source

Use x64 PowerShell 7.4 or later, `tar.exe` with Zstandard support, and the
official x64 Windows builds of GHC 9.14.1 and cabal-install 3.18.2.0. Put
`ghc.exe` and `cabal.exe` on PATH, then run this from the source directory.
[GHC 9.14.1](https://downloads.haskell.org/ghc/9.14.1/) ·
[cabal-install 3.18.2.0](https://downloads.haskell.org/cabal/cabal-install-3.18.2.0/)

```powershell
.\tools\windows\Package.ps1
```

The script checks the SHA-256 digests of the two MSYS2 archives pinned in
[runtime.json](../licenses/windows/runtime.json). It downloads them to
`.work/pack` when needed. To build offline, use `-GmpBinaryArchive` and
`-GmpSourceArchive` with the corresponding local archives.

The script builds the CLI using a Cabal directory under `.work/pack`,
checks the binaries' DLL imports and GNU MP linkage, and runs the staged
CLI with only Windows directories on PATH. It writes
`dist/itonami-<version>-windows-x64.zip` and a matching `.sha256` file.
Use `-OutputDirectory` to choose another destination. Inside the ZIP,
`BUILD-INFO.json` records the dependency versions, binary hashes, and DLL
imports.

See the [third-party notices](../licenses/README.md) for GNU MP source,
license terms, and DLL replacement instructions.
