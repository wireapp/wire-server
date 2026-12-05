{-# LANGUAGE StrictData #-}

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

module Wire.EmailSubsystem.Templates.Meeting where

import Data.Text.Template
import Imports
import Wire.API.User

data MeetingTemplates = MeetingTemplates
  { meetingInvitationEmail :: MeetingEmailTemplate,
    meetingUpdateEmail :: MeetingEmailTemplate,
    meetingCancelEmail :: MeetingEmailTemplate,
    -- | Building blocks of the update email, concatenated into its
    -- @${update_blocks}@ placeholder according to what changed.
    meetingUpdateBlocks :: MeetingUpdateBlocks,
    -- | Clause appended to the invitation sentence through @${host_clause}@
    -- when the inviter is not the host (e.g. @, hosted by ${host_name}@).
    meetingHostClause :: MeetingBlockTemplate,
    -- | Whether this locale's update email has the @${update_blocks}@
    -- placeholder. Locales whose update template was not regenerated for it
    -- keep the previous structure; brig renders their update emails with the
    -- default locale instead.
    meetingUpdateHasBlocks :: Bool
  }

data MeetingUpdateBlocks = MeetingUpdateBlocks
  { updateBlockTime :: MeetingBlockTemplate,
    updateBlockName :: MeetingBlockTemplate,
    updateBlockSummary :: MeetingBlockTemplate
  }

-- | A fragment of a meeting email: 'blockHtml' is inserted verbatim into the
-- HTML template, 'blockText' into the text template.
data MeetingBlockTemplate = MeetingBlockTemplate
  { blockHtml :: Template,
    blockText :: Template
  }

data MeetingEmailTemplate = MeetingEmailTemplate
  { meetingEmailSubject :: Template,
    meetingEmailBodyText :: Template,
    meetingEmailBodyHtml :: Template,
    meetingEmailSender :: EmailAddress,
    meetingEmailSenderName :: Text
  }
