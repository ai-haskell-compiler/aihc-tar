# aihc-tar

A minimal Haskell tar archive library. Version 0.0.1 is an initial,
restricted ustar implementation, not a complete tar implementation.

`Codec.Archive.Tar` exposes `Entry`, `readTar`, and `writeTar`. Both
operations are pure, use strict `ByteString`s, and return `Either String`.
For example:

```haskell
import Codec.Archive.Tar
import qualified Data.ByteString.Char8 as B

archive = writeTar [File (B.pack "hello.txt") 0o644 (B.pack "hello\n")]
entries = archive >>= readTar
```

The codec supports POSIX ustar regular files and directories, including
prefix-based long paths. Paths are byte strings, must be relative and
canonical, and cannot contain NUL, backslash, colon, empty, `.` or `..`
components. File modes are limited to the low twelve bits. Only paths,
modes and file contents are preserved; other metadata is ignored or written
as zero. Checksums, octal sizes, padding and the two-block end marker are
checked.

PAX and GNU extensions, links, special files, compression and extraction are
not supported. This version does **not** claim tar-minefield conformance.
Entries are not checked for duplicates or conflicts and must not be blindly
extracted: callers are responsible for safe filesystem handling, including
symlinks, path collisions, and resource limits. The whole archive and its
contents must fit in memory; checksums do not establish authenticity.

Build and run the tests with `cabal test`. The only library dependencies are
`base` and `bytestring`.
