-- | Extract tar archives.
module Codec.Archive.Tar
  ( ExtractError (..),
    extract,
  )
where

-- | Why an archive was not extracted. The 'Show' instance is the message.
newtype ExtractError = ExtractError String
  deriving (Eq)

instance Show ExtractError where
  show (ExtractError msg) = msg

-- | Extract the tar archive at the first path into the directory at the
-- second path. The directory must already exist.
--
-- A 'Left' value is a rejection and does not create or modify anything in
-- the destination. Every archive is rejected until extraction is implemented.
extract ::
  FilePath ->
  FilePath ->
  IO (Either ExtractError ())
extract _archive _dest =
  pure (Left (ExtractError "tar extraction is not implemented"))
