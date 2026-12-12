module Gremlin.Projection.Schema
  ( initializeSchema
  , projectionSchemaId
  , clearProjection
  ) where

import Control.Monad (forM_)
import Data.Text (Text)
import Gremlin.Database (Database, SqlValue (..), execute)

projectionSchemaId :: Text
projectionSchemaId = "gremlin-projection-v8"

initializeSchema :: Database -> IO ()
initializeSchema database = do
  forM_ schemaStatements $ \statement -> execute database statement []
  execute database
    "INSERT OR IGNORE INTO metadata(key,value) VALUES ('projection_schema',?)"
    [SqlText projectionSchemaId]

clearProjection :: Database -> IO ()
clearProjection database =
  forM_ clearStatements (\statement -> execute database statement [])

schemaStatements :: [Text]
schemaStatements =
  [ "CREATE TABLE IF NOT EXISTS metadata (key TEXT PRIMARY KEY, value TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS settings (key TEXT PRIMARY KEY, key_version INTEGER NOT NULL, value TEXT NOT NULL, revision TEXT NOT NULL, updated_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS applied_events (event_id TEXT PRIMARY KEY, actor TEXT NOT NULL, agent_id TEXT, trust_id TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS issues (id TEXT PRIMARY KEY, title TEXT NOT NULL, body TEXT NOT NULL, status TEXT NOT NULL, priority TEXT, revision TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL, creation_branch TEXT, creation_commit TEXT, creation_dirty INTEGER, archived_at TEXT, removed_at TEXT, removal_reason TEXT, removal_actor TEXT, removal_agent_id TEXT)"
  , "CREATE TABLE IF NOT EXISTS issue_comments (id TEXT PRIMARY KEY, issue_id TEXT NOT NULL REFERENCES issues(id), body TEXT NOT NULL, actor TEXT NOT NULL, agent_id TEXT, created_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS issue_tags (issue_id TEXT NOT NULL REFERENCES issues(id), tag TEXT NOT NULL, PRIMARY KEY(issue_id, tag))"
  , "CREATE TABLE IF NOT EXISTS issue_relations (source_id TEXT NOT NULL REFERENCES issues(id), kind TEXT NOT NULL, target_id TEXT NOT NULL, PRIMARY KEY(source_id, kind, target_id))"
  , "CREATE TABLE IF NOT EXISTS issue_anchors (issue_id TEXT NOT NULL REFERENCES issues(id), path TEXT NOT NULL, snippet TEXT NOT NULL, predicate TEXT NOT NULL, PRIMARY KEY(issue_id,path,snippet))"
  , "CREATE TABLE IF NOT EXISTS issue_resolutions (event_id TEXT PRIMARY KEY, issue_id TEXT NOT NULL REFERENCES issues(id), actor TEXT NOT NULL, agent_id TEXT, forced INTEGER NOT NULL, reason TEXT, failed_anchors TEXT NOT NULL, created_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS documents (id TEXT PRIMARY KEY, path TEXT NOT NULL UNIQUE, title TEXT, content TEXT NOT NULL, revision TEXT NOT NULL, updated_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS document_tags (document_id TEXT NOT NULL REFERENCES documents(id), tag TEXT NOT NULL, PRIMARY KEY(document_id, tag))"
  , "CREATE TABLE IF NOT EXISTS margin_reviews (id TEXT PRIMARY KEY, target_kind TEXT NOT NULL, target_id TEXT NOT NULL, quote TEXT NOT NULL, prefix TEXT NOT NULL, suffix TEXT NOT NULL, body TEXT NOT NULL, actor TEXT NOT NULL, agent_id TEXT, status TEXT NOT NULL, resolution_note TEXT, revision TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL, resolved_at TEXT, resolved_by TEXT)"
  , "CREATE TABLE IF NOT EXISTS margin_review_replies (id TEXT PRIMARY KEY, review_id TEXT NOT NULL REFERENCES margin_reviews(id), body TEXT NOT NULL, actor TEXT NOT NULL, agent_id TEXT, created_at TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS secrets (name TEXT PRIMARY KEY, description TEXT, epoch INTEGER NOT NULL, nonce TEXT NOT NULL, ciphertext TEXT NOT NULL, revision TEXT NOT NULL)"
  , "CREATE TABLE IF NOT EXISTS references_index (source_type TEXT NOT NULL, source_id TEXT NOT NULL, kind TEXT NOT NULL, target TEXT NOT NULL, PRIMARY KEY(source_type, source_id, kind, target))"
  , "CREATE TABLE IF NOT EXISTS conflicts (event_id TEXT PRIMARY KEY, entity_type TEXT NOT NULL, entity_id TEXT NOT NULL, operation TEXT NOT NULL, expected_revision TEXT, actual_revision TEXT, detail TEXT NOT NULL)"
  , "CREATE VIRTUAL TABLE IF NOT EXISTS search_index USING fts5(entity_type UNINDEXED, entity_id UNINDEXED, title, body)"
  , "CREATE INDEX IF NOT EXISTS idx_issue_relations_target ON issue_relations(target_id, kind)"
  , "CREATE INDEX IF NOT EXISTS idx_issue_tags_tag ON issue_tags(tag)"
  , "CREATE INDEX IF NOT EXISTS idx_margin_reviews_target ON margin_reviews(target_kind, target_id, status)"
  , "CREATE INDEX IF NOT EXISTS idx_margin_review_replies_review ON margin_review_replies(review_id, created_at)"
  ]

clearStatements :: [Text]
clearStatements =
  [ "DELETE FROM search_index"
  , "DELETE FROM references_index"
  , "DELETE FROM conflicts"
  , "DELETE FROM margin_review_replies"
  , "DELETE FROM margin_reviews"
  , "DELETE FROM document_tags"
  , "DELETE FROM documents"
  , "DELETE FROM issue_resolutions"
  , "DELETE FROM issue_relations"
  , "DELETE FROM issue_anchors"
  , "DELETE FROM issue_tags"
  , "DELETE FROM issue_comments"
  , "DELETE FROM issues"
  , "DELETE FROM secrets"
  , "DELETE FROM settings"
  , "DELETE FROM applied_events"
  , "DELETE FROM metadata"
  ]
