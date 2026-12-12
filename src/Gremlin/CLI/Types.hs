module Gremlin.CLI.Types
  ( GlobalOptions (..)
  , GremlinRequest (..)
  , GremlinCommand (..)
  , ConfigCommand (..)
  , IssueCommand (..)
  , TagCommand (..)
  , DocCommand (..)
  , ReviewCommand (..)
  , SecretCommand (..)
  , AdminCommand (..)
  , CacheCommand (..)
  , BackupCommand (..)
  , SyncCommand (..)
  , ServeAction (..)
  ) where

import Data.Text (Text)
import GHC.Generics (Generic)
import Gremlin.Types
  ( ArchiveSelection
  , HealthSeverity
  , IssueSort
  , MessageFormat
  , OutputFormat
  , Role
  , TagFilter
  )

data GlobalOptions = GlobalOptions
  { globalRepo :: !(Maybe FilePath)
  , globalIdentity :: !(Maybe FilePath)
  , globalAgentId :: !(Maybe Text)
  , globalMessageFormat :: !(Maybe MessageFormat)
  , globalLockTimeoutSeconds :: !Int
  , globalHistorical :: !Bool
  }
  deriving stock (Eq, Show, Generic)

data GremlinRequest = GremlinRequest !GlobalOptions !GremlinCommand
  deriving stock (Eq, Show, Generic)

data GremlinCommand
  = Init !Bool !Bool
  | Status
  | Doctor !Bool !Bool
  | Cache !CacheCommand
  | Config !ConfigCommand
  | Sync !SyncCommand
  | Grep ![Text] !(Maybe Text) !TagFilter !ArchiveSelection !Int
  | Serve !ServeAction !Int !Bool
  | Tui !Text !TagFilter !(Maybe Text) !ArchiveSelection
  | Issue !IssueCommand
  | Tag !TagCommand
  | Doc !DocCommand
  | Review !ReviewCommand
  | Secret !SecretCommand
  | Export !OutputFormat !(Maybe FilePath)
  | Backup !BackupCommand
  | Admin !AdminCommand
  | Help ![Text]
  | Completions !Text
  | Schema ![Text]
  | Version
  deriving stock (Eq, Show, Generic)

data ConfigCommand
  = ConfigList
  | ConfigGet !Text
  | ConfigSet !Text !Text
  | ConfigUnset !Text
  deriving stock (Eq, Show, Generic)

data CacheCommand = CacheRebuild
  deriving stock (Eq, Show, Generic)

data SyncCommand
  = SyncBoth !Text
  | SyncPull !Text
  | SyncPush !Text
  deriving stock (Eq, Show, Generic)

data ServeAction = ServeAdd | ServeRemove | ServeStop
  deriving stock (Eq, Show, Generic)

data IssueCommand
  = IssueAdd !(Maybe Text) !(Maybe Text) !(Maybe FilePath) ![Text] !(Maybe Text) !Bool !(Maybe Text)
  | IssueBatch !FilePath !Bool
  | IssueList !(Maybe Text) !TagFilter !ArchiveSelection !(Maybe Int) !IssueSort
  | IssueReady !TagFilter !(Maybe Int) !IssueSort
  | IssueShow !Text
  | IssueEdit !Text !(Maybe Text) !(Maybe Text) !(Maybe FilePath) !(Maybe Text) !Bool
  | IssueComment !Text !(Maybe Text) !(Maybe FilePath)
  | IssueClaim !(Maybe Text) !Int
  | IssueRelease !Text !Bool
  | IssueTag !Bool !Text ![Text] !Bool
  | IssueLink !Bool !Text !Text !Text !Bool
  | IssueResolve !Text !Bool !(Maybe Text)
  | IssueReopen !Text !Bool
  | IssueArchive !Bool ![Text] !(Maybe Text) !(Maybe Text) !Bool
  | IssueRemove !Text !Text !Bool
  | IssueLint !Text
  | IssueHealth !TagFilter !(Maybe HealthSeverity) !ArchiveSelection !Bool
  | IssueWhy !Text
  | IssueGrep ![Text] !TagFilter !(Maybe Text) !ArchiveSelection !Int
  deriving stock (Eq, Show, Generic)

data TagCommand
  = TagList !Bool
  | TagRename !Text !Text !Bool !Bool
  | TagRemove !Text !Bool !Bool
  deriving stock (Eq, Show, Generic)

data DocCommand
  = DocAdd !FilePath !(Maybe Text) !(Maybe FilePath) ![Text]
  | DocList !TagFilter !(Maybe Int)
  | DocShow !Text
  | DocEdit !Text !(Maybe Text) !(Maybe FilePath)
  | DocMove !Text !FilePath
  | DocRemove !Text
  | DocTag !Bool !Text ![Text]
  | DocLink !Bool !Text !Text !Text
  deriving stock (Eq, Show, Generic)

data ReviewCommand
  = ReviewList !(Maybe Text) !(Maybe Text) !Bool
  | ReviewShow !Text
  | ReviewOpen !Text !Text !(Maybe Text) !(Maybe Text) !Text
  | ReviewReply !Text !Text
  | ReviewResolve !Text !(Maybe Text)
  | ReviewReopen !Text
  deriving stock (Eq, Show, Generic)

data SecretCommand
  = SecretSet !Text !(Maybe Text) !(Maybe FilePath) !Bool !(Maybe Text)
  | SecretGet !Text
  | SecretList
  | SecretRemove !Text
  deriving stock (Eq, Show, Generic)

data AdminCommand
  = AdminList
  | AdminShow !Text
  | AdminTrust !FilePath !(Maybe Role)
  | AdminRevoke !Text
  | AdminRotate
  | AdminRolesEnable
  | AdminRoleSet !Text !Role
  | AdminGc
  | AdminDeinit !Bool !(Maybe Text)
  | AdminAnchorShow
  | AdminAnchorAccept !Text !Text
  deriving stock (Eq, Show, Generic)

data BackupCommand
  = BackupCreate !FilePath
  | BackupVerify !FilePath
  | BackupRestore !FilePath
  deriving stock (Eq, Show, Generic)
