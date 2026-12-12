-- | Read and write a strict subset of ustar archives.
--
-- "Codec.Archive.Tar.Decode" reads, "Codec.Archive.Tar.Encode" writes, and
-- "Codec.Archive.Tar.Types" holds what they share.
module Codec.Archive.Tar
  ( module Codec.Archive.Tar.Types,
    module Codec.Archive.Tar.Decode,
    module Codec.Archive.Tar.Encode,
  )
where

import Codec.Archive.Tar.Decode
import Codec.Archive.Tar.Encode
import Codec.Archive.Tar.Types
