module Gremlin.Types
  ( MessageFormat (..)
  , GlobalOptions (..)
  , GremlinRequest (..)
  , GremlinCommand (..)
  , IssueCommand (..)
  , DocCommand (..)
  , SecretCommand (..)
  , AdminCommand (..)
  , CacheCommand (..)
  , BackupCommand (..)
  , SyncCommand (..)
  , OutputFormat (..)
  , RelationKind (..)
  , Role (..)
  , VisibilityMode (..)
  , GremlinError (..)
  , issueRefText
  ) where

import Control.Exception (Exception)
import Data.Text (Text)
import GHC.Generics (Generic)

data MessageFormat = Human | Short | Json | JsonLines
  deriving stock (Eq, Generic)

instance Show MessageFormat where
  show Human = "human"
  show Short = "short"
  show Json = "json"
  show JsonLines = "json-lines"

data GlobalOptions = GlobalOptions
  { globalRepo :: !(Maybe FilePath)
  , globalIdentity :: !(Maybe FilePath)
  , globalAgentId :: !(Maybe Text)
  , globalMessageFormat :: !MessageFormat
  , globalLockTimeoutSeconds :: !Int
  , globalHistorical :: !Bool
  }
  deriving stock (Eq, Show, Generic)

data GremlinRequest = GremlinRequest !GlobalOptions !GremlinCommand
  deriving stock (Eq, Show, Generic)

data GremlinCommand
  = Init !Bool !Bool
  | Status
  | Doctor !Bool
  | Cache !CacheCommand
  | Sync !SyncCommand
  | Grep ![Text] !(Maybe Text) !(Maybe Text) !Int
  | Serve !Int !Bool !Bool
  | Issue !IssueCommand
  | Doc !DocCommand
  | Secret !SecretCommand
  | Export !OutputFormat !(Maybe FilePath)
  | Backup !BackupCommand
  | Admin !AdminCommand
  | Help ![Text]
  | Completions !Text
  | Schema ![Text]
  | Version
  deriving stock (Eq, Show, Generic)

data CacheCommand = CacheRebuild
  deriving stock (Eq, Show, Generic)

data SyncCommand
  = SyncBoth !Text
  | SyncPull !Text
  | SyncPush !Text
  deriving stock (Eq, Show, Generic)

data IssueCommand
  = IssueAdd !(Maybe Text) !(Maybe Text) !(Maybe FilePath) ![Text] !Bool !(Maybe Text)
  | IssueBatch !FilePath
  | IssueList !(Maybe Text) !(Maybe Text)
  | IssueReady !(Maybe Text) !(Maybe Text)
  | IssueShow !Text
  | IssueEdit !Text !(Maybe Text) !(Maybe Text) !(Maybe FilePath) !(Maybe Text)
  | IssueComment !Text !(Maybe Text) !(Maybe FilePath)
  | IssueClaim !(Maybe Text) !Int
  | IssueRelease !Text
  | IssueTag !Bool !Text ![Text]
  | IssueLink !Bool !Text !RelationKind !Text
  | IssueResolve !Text !Bool !(Maybe Text)
  | IssueReopen !Text
  | IssueLint !Text
  | IssueGrep ![Text] !(Maybe Text) !(Maybe Text) !Int
  deriving stock (Eq, Show, Generic)

data DocCommand
  = DocAdd !FilePath !(Maybe Text) !(Maybe FilePath) ![Text]
  | DocList !(Maybe Text)
  | DocShow !Text
  | DocEdit !Text !(Maybe Text) !(Maybe FilePath)
  | DocMove !Text !FilePath
  | DocRemove !Text
  | DocTag !Bool !Text ![Text]
  | DocLink !Bool !Text !RelationKind !Text
  deriving stock (Eq, Show, Generic)

data SecretCommand
  = SecretSet !Text !(Maybe Text) !(Maybe FilePath)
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
  | AdminReconcile
  | AdminRolesEnable
  | AdminRoleSet !Text !Role
  | AdminGc
  | AdminAnchorShow
  | AdminAnchorAccept
  deriving stock (Eq, Show, Generic)

data BackupCommand
  = BackupCreate !FilePath
  | BackupVerify !FilePath
  | BackupRestore !FilePath
  deriving stock (Eq, Show, Generic)

data OutputFormat = OutputMarkdown | OutputJson
  deriving stock (Eq, Generic)

instance Show OutputFormat where
  show OutputMarkdown = "markdown"
  show OutputJson = "json"

data RelationKind = Blocks | DependsOn | DuplicateOf | RelatedTo | References
  deriving stock (Eq, Generic)

instance Show RelationKind where
  show Blocks = "blocks"
  show DependsOn = "depends-on"
  show DuplicateOf = "duplicate-of"
  show RelatedTo = "related-to"
  show References = "references"

data Role = RoleMember | RoleAdmin
  deriving stock (Eq, Generic)

instance Show Role where
  show RoleMember = "member"
  show RoleAdmin = "admin"

data VisibilityMode = Private | Public
  deriving stock (Eq, Show, Generic)

data GremlinError = GremlinError
  { gremlinErrorCode :: !Text
  , gremlinErrorMessage :: !Text
  , gremlinErrorHint :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance Exception GremlinError

issueRefText :: Text -> Text
issueRefText value = if value == "" then "<issue>" else value
