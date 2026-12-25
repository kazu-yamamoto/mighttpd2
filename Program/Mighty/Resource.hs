{-# LANGUAGE CPP #-}

module Program.Mighty.Resource (
    amIrootUser,
    setGroupUser,
    lookupGroupID,
    unlimit,
) where

import qualified System.IO.Error as E
import System.Posix

----------------------------------------------------------------

-- | Checking if this process has root privileges.
amIrootUser :: IO Bool
amIrootUser = (== 0) <$> getRealUserID

----------------------------------------------------------------

-- | Setting user and group.
setGroupUser
    :: String
    -- ^ User
    -> String
    -- ^ Group
    -> IO Bool
setGroupUser user group = do
    root <- amIrootUser
    if root
        then do
            gid <- lookupGroupID group
            uid <- userID <$> getUserEntryForName user
            -- Otherwise, the supplementary groups of root are kept.
            setGroups [gid]
            setGroupID gid
            setUserID uid
            return True
        else
            return False

-- | Looking up the ID of a group. "root" is 0 even if it does not exist,
--   since the group is called "wheel" on macOS and BSD.
lookupGroupID :: String -> IO GroupID
lookupGroupID group = E.catchIOError (groupID <$> getGroupEntryForName group) $ \e ->
    if group == "root" && E.isDoesNotExistError e then return 0 else E.ioError e

----------------------------------------------------------------

-- | Set the limit of open files.
unlimit :: Integer -> IO ()
unlimit limit = handleIOError (\_ -> return ()) $ do
    hard <- hardLimit <$> getResourceLimit ResourceOpenFiles
    let lim =
            if hard == ResourceLimitInfinity
                then
                    ResourceLimits (ResourceLimit limit) hard
                else
                    ResourceLimits hard hard
    setResourceLimit ResourceOpenFiles lim
  where
    handleIOError = flip E.catchIOError
