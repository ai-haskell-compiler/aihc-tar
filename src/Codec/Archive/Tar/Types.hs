-- | The values the reader yields and the encoder takes, with the errors and
-- limits of the reader.
module Codec.Archive.Tar.Types
  ( NumericField (..),
    NameField (..),
    Limit (..),
    Limits (..),
    defaultLimits,
    Error (..),
    Entry (..),
    Content (..),
  )
where

import Data.ByteString (ByteString)
import Data.Word (Word8)

-- | A header field stored as an octal number.
data NumericField
  = Mode
  | UserId
  | GroupId
  | Size
  | ModificationTime
  | Checksum
  | DeviceMajor
  | DeviceMinor
  deriving (Eq, Show)

-- | A header field that holds a NUL-terminated path.
data NameField
  = Name
  | Prefix
  | LinkName
  deriving (Eq, Show)

-- | Which resource limit an archive went over.
data Limit
  = EntryCount
  | MemberSize
  | TotalSize
  | HeaderBodySize
  deriving (Eq, Show)

-- | Bounds on what one archive may ask of the reader.
data Limits = Limits
  { -- | Members, including links and directories.
    maxEntries :: Int,
    -- | The declared body of one regular file, in bytes.
    maxMemberSize :: Int,
    -- | The declared bodies of all regular files together, in bytes.
    maxTotalSize :: Int,
    -- | The body of one pax or GNU extended header, in bytes.
    maxHeaderBodySize :: Int,
    -- | Skip the path checks, so paths may repeat and nest freely, as in an
    -- append-only log. Entries come out in archive order and are not safe to
    -- extract blindly.
    allowDuplicates :: Bool
  }
  deriving (Eq, Show)

-- | One million members, 4 GiB per file, 16 GiB in all, 1 MiB of extended
-- header.
defaultLimits :: Limits
defaultLimits =
  Limits
    { maxEntries = 1000000,
      maxMemberSize = 4 * 1024 ^ (3 :: Int),
      maxTotalSize = 16 * 1024 ^ (3 :: Int),
      maxHeaderBodySize = 1024 * 1024,
      allowDuplicates = False
    }

-- | Why reading an archive stopped.
data Error
  = -- | Fewer than 512 bytes were left where a header was required.
    TruncatedHeader
  | -- | The declared body, including its block padding, does not fit.
    TruncatedBody
  | -- | The archive ended without the two zero blocks that end an archive.
    MissingEndMarker
  | -- | The end marker was a single zero block.
    LoneZeroBlock
  | -- | A header followed a single zero block.
    MemberAfterZeroBlock
  | -- | Bytes followed the two zero blocks that end an archive.
    TrailingBytes
  | -- | The header checksum does not match the unsigned sum of its bytes.
    BadChecksum
  | -- | A numeric field was not octal digits followed by NUL or space.
    InvalidOctal NumericField
  | -- | A numeric field does not fit in memory.
    FieldTooLarge NumericField
  | -- | A pax or GNU long-name record is malformed, or sets something
    -- other than a path.
    InvalidExtendedHeader
  | -- | A link has a non-zero size.
    NonZeroLinkSize
  | -- | A link target is empty, absolute, not UTF-8, escapes the
    -- destination, or a hardlink does not name an earlier regular file with
    -- the same mode.
    InvalidLinkTarget
  | -- | A resource limit was exceeded.
    LimitExceeded Limit
  | -- | The type flag is not a supported member type.
    UnsupportedTypeFlag Word8
  | -- | The magic is not the POSIX @ustar\\0@ magic.
    UnrecognizedFormat
  | -- | The ustar version is not @00@.
    UnsupportedVersion
  | -- | The twelve header bytes after the prefix are not NUL.
    NonZeroHeaderPadding
  | -- | Bytes other than NUL followed the NUL that ends a name.
    JunkAfterNul NameField
  | -- | The path has no components.
    EmptyPath
  | -- | The path is absolute.
    AbsolutePath
  | -- | A path component is empty, as in @a//b@.
    EmptyPathComponent
  | -- | A path component is @.@.
    DotPathComponent
  | -- | A path component is @..@.
    ParentPathComponent
  | -- | A path byte is outside ASCII.
    NonAsciiPath
  | -- | A path contains a NUL byte.
    NulInPath
  | -- | A path contains a backslash.
    BackslashInPath
  | -- | A path contains a colon, as in a drive letter.
    ColonInPath
  | -- | A regular file's name ends in @/@.
    TrailingSlashOnFile
  | -- | A directory header declares a non-zero size.
    NonZeroDirectorySize
  | -- | The same path is used by two members that are not both directories.
    DuplicatePath
  | -- | A regular file's path is a prefix of another member's path.
    FilePathPrefix
  deriving (Eq, Show)

-- | One member, in archive order.
--
-- 'entryComponents' are the bytes of each path segment. A segment contains
-- no slashes.
data Entry = Entry
  { entryComponents :: [ByteString],
    entryContent :: Content
  }
  deriving (Eq, Show)

-- | The payload of an entry. Modes other than the owner-execute bit of a
-- regular file are not part of the result.
--
-- A regular file is yielded once its body bytes have all arrived, as one
-- strict 'ByteString'.
data Content
  = Regular
      { regularExecutable :: Bool,
        regularBytes :: ByteString
      }
  | Directory
  | -- | A symbolic link and its target.
    Symlink ByteString
  | -- | A hard link to an earlier regular file, as path segments.
    Hardlink [ByteString]
  deriving (Eq, Show)
