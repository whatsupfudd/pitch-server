{-# LANGUAGE QuasiQuotes #-}

module DB.Statements where

import Data.Int (Int16, Int32, Int64)
import Data.Maybe (isJust, fromMaybe)
import Data.Text (Text, unpack, pack)
import Data.Time (UTCTime, NominalDiffTime, addUTCTime, getCurrentTime)
import Data.Vector (Vector)
import qualified Data.Vector as Vc
import Data.UUID (UUID)

import Hasql.Session (Session, statement)
import Hasql.Pool (Pool, use)
import qualified Hasql.TH as TH
import qualified Hasql.Statement as St

import qualified Presentation.Types as Pr

{-
CREATE TABLE presentations (
    uid SERIAL PRIMARY KEY
    , eid uuid NOT NULL -- External ID from Haskell
    , pname varchar(128) NOT NULL
    , notes TEXT NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}

insertPresentation :: St.Statement (UUID, Text, Text) Int32
insertPresentation =
  [TH.singletonStatement|
    insert into
      presentations (eid, pname, notes)
    values
      ($1::uuid, $2::text, $3::text)
    returning uid::int4
  |]


{-
CREATE TABLE scenarios (
    uid SERIAL PRIMARY KEY
    , prez_fk INTEGER NOT NULL REFERENCES presentations(uid) ON DELETE CASCADE
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertScenario :: St.Statement Int32 Int32
insertScenario =
  [TH.singletonStatement|
    insert into
      scenarios (prez_fk)
    values
      ($1::int4)
    returning uid::int4
  |]


{-
CREATE TABLE acts (
    uid SERIAL PRIMARY KEY
    , eid uuid not null -- External ID from Act.idA
    , scenario_fk INTEGER NOT NULL REFERENCES scenarios(uid) ON DELETE CASCADE
    , seqNbr INTEGER NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}

insertAct :: St.Statement (UUID, Int32, Int32) Int32
insertAct =
  [TH.singletonStatement|
    insert into
      acts (eid, scenario_fk, seqNbr)
    values
      ($1::uuid, $2::int4, $3::int4)
    returning uid::int4
  |]


{-
CREATE TABLE scenes (
    uid SERIAL PRIMARY KEY
    , eid uuid not null -- External ID from Act.idA
    , act_fk INTEGER NOT NULL REFERENCES acts(uid) ON DELETE CASCADE
    , seqNbr INTEGER NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertScene :: St.Statement (UUID, Int32, Int32) Int32
insertScene =
  [TH.singletonStatement|
    insert into
      scenes (eid, act_fk, seqNbr)
    values
      ($1::uuid, $2::int4, $3::int4)
    returning uid::int4
  |]


{-
CREATE TABLE actions (
    uid SERIAL PRIMARY KEY
    , scene_fk INTEGER NOT NULL REFERENCES scenes(uid) ON DELETE CASCADE
    , seqNbr INTEGER NOT NULL
    , kind action_type NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertAction :: St.Statement (Int32, Int32, Text) Int32
insertAction =
  [TH.singletonStatement|
    insert into
      actions (scene_fk, seqNbr, kind)
    values
      ($1::int4, $2::int4, $3::text::action_type)
    returning uid::int4
  |]


{-
CREATE TABLE dialogues (
    uid SERIAL PRIMARY KEY
    , action_fk INTEGER NOT NULL REFERENCES actions(uid) ON DELETE CASCADE
    , actor varchar(128) NOT NULL
    , dtext TEXT NOT NULL
    , influence TEXT
    , seqNbr INTEGER NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertDialogue :: St.Statement (Int32, Text, Text, Maybe Text, Int32) Int32
insertDialogue =
  [TH.singletonStatement|
    insert into
      dialogues (action_fk, actor, dtext, influence, seqNbr)
    values
      ($1::int4, $2::text, $3::text, $4::text?, $5::int4)
    returning uid::int4
  |]


{-
CREATE TABLE manipulations (
    uid SERIAL PRIMARY KEY
    , action_fk INTEGER NOT NULL REFERENCES actions(uid) ON DELETE CASCADE
    , kind manipulation_type NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertManipulation :: St.Statement (Int32, Text) Int32
insertManipulation =
  [TH.singletonStatement|
    insert into
      manipulations (action_fk, kind)
    values
      ($1::int4, $2::text::manipulation_type)
    returning uid::int4
  |]


{-
CREATE TABLE logic_defs (
    uid SERIAL PRIMARY KEY
    , manipulation_fk INTEGER NOT NULL REFERENCES manipulations(uid) ON DELETE CASCADE
    , code TEXT NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertLogicDef :: St.Statement (Int32, Text) Int32
insertLogicDef =
  [TH.singletonStatement|
    insert into
      logic_defs (manipulation_fk, code)
    values
      ($1::int4, $2::text)
    returning uid::int4
  |]


{-
CREATE TABLE movement_defs (
    uid SERIAL PRIMARY KEY
    , manipulation_fk INTEGER NOT NULL REFERENCES manipulations(uid) ON DELETE CASCADE
    , prop varchar(128) NOT NULL
    , position TEXT NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertMovementDef :: St.Statement (Int32, Text, Text) Int32
insertMovementDef =
  [TH.singletonStatement|
    insert into
      movement_defs (manipulation_fk, prop, position)
    values
      ($1::int4, $2::text, $3::text)
    returning uid::int4
  |]


{-
create table dialogueResources (
    uid SERIAL PRIMARY KEY
    , dialogue_fk INTEGER NOT NULL REFERENCES dialogues(uid) ON DELETE CASCADE
    , kind resource_type NOT NULL
    , content TEXT NOT NULL
    , seqnbr INTEGER NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertDialogueResource :: St.Statement (Int32, Text, Text, Int32) Int32
insertDialogueResource =
  [TH.singletonStatement|
    insert into
      dialogueResources (dialogue_fk, kind, content, seqnbr)
    values
      ($1::int4, $2::text::resource_type, $3::text, $4::int4)
    returning uid::int4
  |]


{-
create table dialogueDerivative (
    uid SERIAL PRIMARY KEY
    , dialogue_fk INTEGER NOT NULL REFERENCES dialogues(uid) ON DELETE CASCADE
    , resource_fk INTEGER REFERENCES dialogueResources(uid) ON DELETE CASCADE
    , kind derivative_type NOT NULL
    , filePath varchar(1024) NOT NULL
    , created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);
-}
insertDialogueDerivative :: St.Statement (Int32, Int32, Text, Text) Int32
insertDialogueDerivative =
  [TH.singletonStatement|
    insert into
      dialogueDerivative (dialogue_fk, resource_fk, kind, filePath)
    values
      ($1::int4, $2::int4, $3::text::derivative_type, $4::text)
    returning uid::int4
  |]


type RawPrezOut = (Int32, UUID, Text, Text, Int32, UTCTime, Int32, UUID, Int32, UTCTime)

getPresentationByID :: Int32 -> Session (Vector RawPrezOut)
getPresentationByID pid =
  statement pid [TH.vectorStatement|
    select a.uid::int4, a.eid::uuid, a.pname::text, a.notes::text
      , b.uid::int4, b.created_at::timestamptz
      , c.uid::int4, c.eid::uuid, c.seqNbr::int4, c.created_at::timestamptz
    from presentations as a
    join scenarios as b on a.uid = b.prez_fk
    join acts as c on b.uid = c.scenario_fk
    where a.uid = $1::int4
    order by c.seqNbr
  |]


--- Client ----
clientValidateClient :: Int32 -> Session (Maybe (Int32, Int32))
clientValidateClient uid =
  statement uid [TH.maybeStatement|
    select 1::int4, count(b.reason)::int4
    from cconnection a
    left join ccancel b on a.uid = b.connection_fk
    where a.uid = $1::int4
  |]

authUserFromNameSecret :: Text -> Text -> Session (Maybe (Int32, UUID))
authUserFromNameSecret name secret =
  statement (name, secret) [TH.maybeStatement|
    select a.uid::int4, a.eid::uuid
    from account a
    join authentication b on b.account_fk = a.uid
    where a.name = $1::text and b.method = 1 and b.secret = $2::text
  |]


startNewConnection :: Int32 -> Text -> Session Int32
startNewConnection accountID token =
  statement (accountID, token) [TH.singletonStatement|
    insert into cconnection (account_fk, token) values ($1::int4, $2::text)
    returning uid::int4
  |]