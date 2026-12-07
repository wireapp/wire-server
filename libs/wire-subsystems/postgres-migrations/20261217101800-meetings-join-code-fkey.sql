-- This file is part of the Wire Server implementation.
--
-- Copyright (C) 2026 Wire Swiss GmbH <opensource@wire.com>
--
-- This program is free software: you can redistribute it and/or modify it under
-- the terms of the GNU Affero General Public License as published by the Free
-- Software Foundation, either version 3 of the License, or (at your option) any
-- later version.
--
-- This program is distributed in the hope that it will be useful, but WITHOUT
-- ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
-- FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
-- details.
--
-- You should have received a copy of the GNU Affero General Public License along
-- with this program. If not, see <https://www.gnu.org/licenses/>.

-- WPB-29362: require a join-code row for every meeting (WPB-29361) in the
-- database (the row may be expired; liveness is not checked). A meeting's
-- join code is the conversation_codes row with target 'meeting' whose
-- `conversation` column holds the meeting id (see
-- Wire.CodeStore.Postgres.insertTuple). Code keys are derived from the
-- referent id (Wire.CodeStore.Code.mkKey) and meeting and conversation ids
-- are distinct random UUIDs, so each `conversation` value already has at most
-- one row; the unique constraint makes that explicit and lets the meetings
-- primary key reference it. Known limitation: INSERT ... ON CONFLICT (key)
-- only absorbs conflicts on the key, so two concurrent first inserts of the
-- same code can now fail on this constraint instead of upserting.

ALTER TABLE conversation_codes
  ADD CONSTRAINT conversation_codes_conversation_key UNIQUE (conversation);

-- NO ACTION: galley deletes the meeting row before its code row. Code
-- rotation upserts the row in place, keeping `conversation`.
ALTER TABLE meetings
  ADD CONSTRAINT meetings_join_code_fkey
    FOREIGN KEY (id) REFERENCES conversation_codes (conversation);
