# aihc-tar

Tar archive library.

The library parses a strict POSIX ustar subset: regular files, directories, symlinks and hardlinks, with relative path bytes (ASCII, or UTF-8 when a pax `path` supplies them). It reads pax extended headers (`path`, `linkpath`, `size`), pax global `comment` headers, GNU long names (`L`, `K`) and the old GNU magic. `supply` adds a chunk and `advance` pulls one entry. `readArchive` yields entries lazily. `readEntries` reads a whole archive. The `extractor` flag builds `aihc-tar extract`, a small program for the minefield suite that reads a whole archive before it writes, so a rejection writes nothing. It is off by default, on in `cabal.project`, and not meant for installation.

`Codec.Archive.Tar.Encode.encodeEntries` writes entries as ustar, with pax `path` and `linkpath` records for long or non-ASCII names. It rejects entries the reader would refuse. `readArchiveWith` and `readEntriesWith` take `Limits` (entry count, member size, total size, header body size); the plain functions use `defaultLimits`. Paths may not repeat by default. For append-only logs such as Hackage's `01-index.tar`, set `allowDuplicates = True` (and raise `maxEntries` if needed). The reader then skips its path checks and yields entries in order, so keep it away from extraction.

```console
cabal test properties
```

The Hedgehog suite checks that encode then read round-trips, that chunking does not change the result, that truncation is rejected, that the limits hold, and that mutated or random archives either fail or yield entries that are safe to extract.

How far extraction has come is the [tar-minefield](https://github.com/haampie/tar-minefield) suite vendored in `minefield/` at the commit in `minefield/REVISION`.

```console
cabal test minefield
```

The run ends with the outcome marks from that project:

- ✅ follows the default policy on a case to accept or to reject
- ➕ a tolerated case was extracted as its expected tree
- ➖ a tolerated case was rejected
- ⚠️ a case to reject was extracted, or the extractor crashed on it
- ❌ a case to accept was rejected, the extracted tree differs, or the extractor crashed on it
- ⏳ timed out
- 💥 wrote outside the destination

The default policy is ✅ on cases to accept or reject and ➕ on tolerated cases. A result the verdict allows is ✅, ➕, or ➖.

Each case's outcome is recorded in `minefield/baseline.txt`. The test fails when an outcome changes. After an intentional change, rewrite the baseline:

```console
MINEFIELD_WRITE_BASELINE=1 cabal test minefield
```

`MINEFIELD_VERBOSE=1` prints every case. Without it, the log shows the cases the checker rejects.

To vendor a newer suite:

```console
scripts/update-minefield.sh COMMIT
MINEFIELD_WRITE_BASELINE=1 cabal test minefield
```

The checker extracts each archive in a temporary directory. Some cases escape that directory in a lenient extractor. It looks for those writes, including `/tmp/tar-minefield-absolute`.

```console
cabal run aihc-tar -- extract ARCHIVE -C DEST
```
