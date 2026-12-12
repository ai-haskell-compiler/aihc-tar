# Changelog

## 0.0.1

First release.

- Strict reader for a subset of ustar: regular files, directories, symlinks and hardlinks. Paths are relative, clean and ASCII, or UTF-8 when a pax `path` supplies them.
- Pax extended headers (`path`, `linkpath`, `size`), pax global `comment` headers, GNU long names (`L`, `K`) and the old GNU magic.
- Pure, incremental interface (`supply`, `advance`), plus `readArchive` for lazy input and `readEntries` for a whole archive.
- Checks between members: no repeated files, nothing created under a file, symlinks that stay inside the destination, hardlinks to an earlier regular file.
- `Limits` on entry count, member size, total size and extended header size. `allowDuplicates` turns off the path checks for append-only logs such as Hackage's `01-index.tar`.
- `Codec.Archive.Tar.Encode.encodeEntries` writes ustar, with pax records for long or non-ASCII names.
- Passes all 188 cases of the vendored tar-minefield suite, and a Hedgehog property suite.
