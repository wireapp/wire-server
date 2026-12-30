{-# LANGUAGE TemplateHaskell #-}

-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option)
-- any later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
-- FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
-- for more details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

-- | The audit event: a record of who touched personal data, what they did,
-- when, and why (§76 BDSG).
--
-- The JSON format is versioned (@audit_v@) and persisted outside of
-- wire-server, so any change to field names or shapes requires a new version
-- and a coordinated rollout with the audit consumer.
--
-- Data minimisation: events carry IDs, never content data (e.g. message text)
-- and never secrets (token, cookie or key values).
module Wire.API.AuditLog.Event
  ( -- * Event
    AuditEvent (..),
    validateAuditEvent,

    -- * Parts
    AuditVersion (..),
    AuditEventId (..),
    EventType (..),
    Outcome (..),
    Datapoint (..),
    Subject (..),
    subjectTeamId,
    ActorType (..),
    Actor (..),
    SourceComponent (..),
    Source (..),
    Emitter (..),
    Change (..),
    Disclosure (..),
    Justification (..),
    Failure (..),
  )
where

import Control.Arrow ((&&&))
import Control.Lens (makePrisms)
import Data.Aeson (FromJSON, ToJSON)
import Data.Aeson qualified as A
import Data.Aeson.Types qualified as A
import Data.Id
import Data.Json.Util (UTCTimeMillis)
import Data.OpenApi qualified as S
import Data.Schema
import Data.UUID (UUID)
import Imports
import Test.QuickCheck (Gen, oneof)
import Wire.API.Team.Role (Role)
import Wire.Arbitrary (Arbitrary (..), GenericUniform (..))

--------------------------------------------------------------------------------
-- Parts

-- | Version of the JSON format. Bump it (add a constructor) on any breaking
-- change.
data AuditVersion = AuditV1
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)
  deriving (Arbitrary) via (GenericUniform AuditVersion)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema AuditVersion)

instance ToSchema AuditVersion where
  schema = namedEnum @Integer "AuditVersion" $ element 1 AuditV1

-- | Identifies one audit event. It is generated once, when the trigger is
-- built, and stays the same across retries, so it can be used for dedup.
newtype AuditEventId = AuditEventId {unAuditEventId :: UUID}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Arbitrary)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema AuditEventId)

instance ToSchema AuditEventId where
  schema = AuditEventId <$> (.unAuditEventId) .= uuidSchema

data EventType
  = EventCreate
  | EventRead
  | EventUpdate
  | EventDelete
  | EventDisclosure
  | EventFailed
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)
  deriving (Arbitrary) via (GenericUniform EventType)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema EventType)

instance ToSchema EventType where
  schema =
    namedEnum @Text "AuditEventType" $
      mconcat
        [ element "CREATE" EventCreate,
          element "READ" EventRead,
          element "UPDATE" EventUpdate,
          element "DELETE" EventDelete,
          element "DISCLOSURE" EventDisclosure,
          element "FAILED" EventFailed
        ]

-- | Provisional decision (WPB-30966): FAILED events have outcome @failure@,
-- all other event types have outcome @success@. To be confirmed before audit
-- events are persisted; until then the parser does not enforce it.
data Outcome = OutcomeSuccess | OutcomeFailure
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)
  deriving (Arbitrary) via (GenericUniform Outcome)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Outcome)

instance ToSchema Outcome where
  schema =
    namedEnum @Text "AuditOutcome" $
      element "success" OutcomeSuccess
        <> element "failure" OutcomeFailure

-- | The kind of personal data that was touched, e.g. @team.member.role@.
newtype Datapoint = Datapoint {unDatapoint :: Text}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Arbitrary, IsString)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Datapoint)

instance ToSchema Datapoint where
  schema = Datapoint <$> (.unDatapoint) .= schema

-- | Whose data was touched. Users are identified by user ID, never by email.
data Subject
  = SubjectUser UserId (Maybe TeamId)
  | SubjectTeam TeamId
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform Subject)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Subject)

-- | The team the subject belongs to, if any. The audit consumer stores it in
-- its own column, so it can be filtered on.
subjectTeamId :: Subject -> Maybe TeamId
subjectTeamId (SubjectUser _ mtid) = mtid
subjectTeamId (SubjectTeam tid) = Just tid

data SubjectType = SubjectTypeUser | SubjectTypeTeam
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)

instance ToSchema SubjectType where
  schema =
    namedEnum @Text "AuditSubjectType" $
      element "user" SubjectTypeUser
        <> element "team" SubjectTypeTeam

-- | Flat wire representation of 'Subject': @{type, id, team_id}@.
data SubjectRaw = SubjectRaw
  { subjectRawType :: SubjectType,
    subjectRawId :: UUID,
    subjectRawTeamId :: Maybe TeamId
  }

instance ToSchema Subject where
  schema = namedObject "AuditSubject" $ toRaw .= withParser rawSchema fromRaw
    where
      rawSchema :: ObjectSchema SwaggerDoc SubjectRaw
      rawSchema =
        SubjectRaw
          <$> (.subjectRawType) .= field "type" schema
          <*> (.subjectRawId) .= field "id" uuidSchema
          <*> (.subjectRawTeamId) .= optField "team_id" (maybeWithDefault A.Null schema)

      toRaw :: Subject -> SubjectRaw
      toRaw (SubjectUser uid mtid) = SubjectRaw SubjectTypeUser (toUUID uid) mtid
      toRaw (SubjectTeam tid) = SubjectRaw SubjectTypeTeam (toUUID tid) (Just tid)

      fromRaw :: SubjectRaw -> A.Parser Subject
      fromRaw (SubjectRaw SubjectTypeUser uid mtid) = pure $ SubjectUser (Id uid) mtid
      fromRaw (SubjectRaw SubjectTypeTeam tid mtid)
        | maybe True ((== tid) . toUUID) mtid = pure $ SubjectTeam (Id tid)
        | otherwise = fail "subject: team_id must equal id for a team subject"

-- | Who did it. Only these actors are in scope; end users acting on their own
-- data are not logged (see 'Wire.API.AuditLog.Actor.classifyActor').
data ActorType
  = ActorTeamAdmin
  | ActorWireSupport
  | ActorSystem
  | ActorInternalApi
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)
  deriving (Arbitrary) via (GenericUniform ActorType)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema ActorType)

instance ToSchema ActorType where
  schema =
    namedEnum @Text "AuditActorType" $
      mconcat
        [ element "team_admin" ActorTeamAdmin,
          element "wire_support" ActorWireSupport,
          element "system" ActorSystem,
          element "internal_api" ActorInternalApi
        ]

-- | The actor ID depends on the actor type: a user ID for a team admin, a
-- SCIM token ID for SCIM, the job name for the system, an operator ID for
-- Wire support, and none for an internal API call.
data Actor = Actor
  { actorType :: ActorType,
    actorId :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform Actor)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Actor)

instance ToSchema Actor where
  schema =
    namedObject "AuditActor" $
      Actor
        <$> (.actorType) .= field "type" schema
        <*> (.actorId) .= optField "id" (maybeWithDefault A.Null schema)

-- | Where the request entered the system.
data SourceComponent
  = SourcePublicApi
  | SourceInternalApi
  | SourceScim
  | SourceStern
  | SourceSystem
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)
  deriving (Arbitrary) via (GenericUniform SourceComponent)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema SourceComponent)

instance ToSchema SourceComponent where
  schema =
    namedEnum @Text "AuditSourceComponent" $
      mconcat
        [ element "public_api" SourcePublicApi,
          element "internal_api" SourceInternalApi,
          element "scim" SourceScim,
          element "stern" SourceStern,
          element "system" SourceSystem
        ]

data Source = Source
  { sourceComponent :: SourceComponent,
    -- | The emitting service, e.g. @galley@.
    sourceService :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform Source)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Source)

instance ToSchema Source where
  schema =
    namedObject "AuditSource" $
      Source
        <$> (.sourceComponent) .= field "component" schema
        <*> (.sourceService) .= field "service" schema

-- | The emitting process instance and its per-instance sequence number. Both
-- are supplied by the caller; how they are assigned is not decided here.
data Emitter = Emitter
  { emitterInstance :: Text,
    emitterSeq :: Word64
  }
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform Emitter)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Emitter)

instance ToSchema Emitter where
  schema =
    namedObject "AuditEmitter" $
      Emitter
        <$> (.emitterInstance) .= field "instance" schema
        <*> (.emitterSeq) .= field "seq" schema

-- | One changed value. There is one constructor per datapoint, so only
-- values of known, typed shapes can be logged (no free-form values that could
-- carry content data or secrets). On the wire every change has the same flat
-- shape: @{field, before, after}@.
data Change
  = -- | Team role before and after.
    RoleChanged Role Role
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform Change)

data ChangeField = ChangeFieldRole
  deriving stock (Eq, Ord, Show, Bounded, Enum, Generic)

instance ToSchema ChangeField where
  schema = namedEnum @Text "AuditChangeField" $ element "role" ChangeFieldRole

makePrisms ''Change

instance ToSchema Change where
  schema =
    namedObject "AuditChange" $
      snd <$> (toField &&& id) .= bind (fst .= field "field" schema) (snd .= dispatch fieldSchema)
    where
      toField :: Change -> ChangeField
      toField RoleChanged {} = ChangeFieldRole

      fieldSchema :: ChangeField -> ObjectSchema SwaggerDoc Change
      fieldSchema ChangeFieldRole = tag _RoleChanged beforeAfter

      beforeAfter :: (ToSchema a) => ObjectSchema SwaggerDoc (a, a)
      beforeAfter =
        (,)
          <$> fst .= field "before" schema
          <*> snd .= field "after" schema

-- Standalone, because the 'makePrisms' splice above hides later instances
-- from deriving clauses written before it.
deriving via (Schema Change) instance ToJSON Change

deriving via (Schema Change) instance FromJSON Change

deriving via (Schema Change) instance S.ToSchema Change

-- | Required for DISCLOSURE events.
data Disclosure = Disclosure
  { disclosureRecipient :: Text,
    disclosureScope :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving (Arbitrary) via (GenericUniform Disclosure)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Disclosure)

instance ToSchema Disclosure where
  schema =
    namedObject "AuditDisclosure" $
      Disclosure
        <$> (.disclosureRecipient) .= field "recipient" schema
        <*> (.disclosureScope) .= field "scope" schema

-- | Why Wire support accessed the data. Required for READ and DISCLOSURE by
-- Wire support.
--
-- TODO: this is meant to be a fixed list, which is not defined yet. Replace
-- the text with an enum once it is.
newtype Justification = Justification {unJustification :: Text}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Arbitrary)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Justification)

instance ToSchema Justification where
  schema = Justification <$> (.unJustification) .= schema

-- | Required for FAILED events. The reason must not contain internal error
-- details.
--
-- TODO: this is meant to be a short enum, which is not defined yet. Replace
-- the text with an enum once it is.
newtype Failure = Failure {failureReason :: Text}
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Arbitrary)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema Failure)

instance ToSchema Failure where
  schema = namedObject "AuditFailure" $ Failure <$> (.failureReason) .= field "reason" schema

--------------------------------------------------------------------------------
-- Event

data AuditEvent = AuditEvent
  { auditEventId :: AuditEventId,
    auditEventVersion :: AuditVersion,
    auditEventTimestamp :: UTCTimeMillis,
    auditEventType :: EventType,
    auditEventOutcome :: Outcome,
    auditEventDatapoint :: Datapoint,
    auditEventSubject :: Subject,
    auditEventActor :: Actor,
    auditEventSource :: Source,
    auditEventRequestId :: RequestId,
    auditEventEmitter :: Emitter,
    auditEventChanges :: Maybe [Change],
    auditEventDisclosure :: Maybe Disclosure,
    auditEventJustification :: Maybe Justification,
    auditEventFailure :: Maybe Failure,
    -- | The event that caused this one, if any (one request, many events).
    auditEventParentId :: Maybe AuditEventId
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, S.ToSchema) via (Schema AuditEvent)

instance ToSchema AuditEvent where
  schema =
    namedObject "AuditEvent" $
      withParser eventObjectSchema (either fail pure . validateAuditEvent)
    where
      eventObjectSchema :: ObjectSchema SwaggerDoc AuditEvent
      eventObjectSchema =
        AuditEvent
          <$> (.auditEventId) .= field "event_id" schema
          <*> (.auditEventVersion) .= field "audit_v" schema
          <*> (.auditEventTimestamp) .= field "timestamp" schema
          <*> (.auditEventType) .= field "event_type" schema
          <*> (.auditEventOutcome) .= field "outcome" schema
          <*> (.auditEventDatapoint) .= field "datapoint" schema
          <*> (.auditEventSubject) .= field "subject" schema
          <*> (.auditEventActor) .= field "actor" schema
          <*> (.auditEventSource) .= field "source" schema
          <*> (.auditEventRequestId) .= field "request_id" schema
          <*> (.auditEventEmitter) .= field "emitter" schema
          <*> (.auditEventChanges) .= optField "changes" (maybeWithDefault A.Null (array schema))
          <*> (.auditEventDisclosure) .= optField "disclosure" (maybeWithDefault A.Null schema)
          <*> (.auditEventJustification) .= optField "justification" (maybeWithDefault A.Null schema)
          <*> (.auditEventFailure) .= optField "failure" (maybeWithDefault A.Null schema)
          <*> (.auditEventParentId) .= optField "parent_event_id" (maybeWithDefault A.Null schema)

-- | Checks the extra fields each event type requires:
--
-- * UPDATE needs non-empty @changes@
-- * DISCLOSURE needs @disclosure@
-- * FAILED needs @failure@
-- * READ and DISCLOSURE by Wire support need @justification@
--
-- The JSON parser runs this check, so a consumer never accepts an invalid
-- event.
validateAuditEvent :: AuditEvent -> Either String AuditEvent
validateAuditEvent ev = do
  case ev.auditEventType of
    EventUpdate ->
      unless (maybe False (not . null) ev.auditEventChanges) $
        Left "audit event: UPDATE requires changes"
    EventDisclosure ->
      unless (isJust ev.auditEventDisclosure) $
        Left "audit event: DISCLOSURE requires disclosure"
    EventFailed ->
      unless (isJust ev.auditEventFailure) $
        Left "audit event: FAILED requires failure"
    _ -> pure ()
  when
    ( ev.auditEventActor.actorType == ActorWireSupport
        && ev.auditEventType `elem` [EventRead, EventDisclosure]
        && isNothing ev.auditEventJustification
    )
    $ Left "audit event: READ and DISCLOSURE by wire_support require justification"
  pure ev

-- | Generates valid events only.
instance Arbitrary AuditEvent where
  arbitrary = do
    ty <- arbitrary
    actor <- arbitrary
    let required :: Bool -> Gen a -> Gen (Maybe a)
        required True g = Just <$> g
        required False g = oneof [pure Nothing, Just <$> g]
    AuditEvent
      <$> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> pure ty
      <*> pure (if ty == EventFailed then OutcomeFailure else OutcomeSuccess)
      <*> arbitrary
      <*> arbitrary
      <*> pure actor
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> required (ty == EventUpdate) ((:) <$> arbitrary <*> arbitrary)
      <*> required (ty == EventDisclosure) arbitrary
      <*> required (actor.actorType == ActorWireSupport && ty `elem` [EventRead, EventDisclosure]) arbitrary
      <*> required (ty == EventFailed) arbitrary
      <*> arbitrary
