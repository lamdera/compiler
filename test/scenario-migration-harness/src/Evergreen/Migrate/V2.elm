module Evergreen.Migrate.V2 exposing (..)

{-| Uses the current Types rather than Evergreen.V2.Types, as `lamdera check` has it while it
compiles LamderaGenerated.
-}

import Evergreen.V1.Types
import Lamdera.Migrations exposing (..)
import Types


frontendModel : Evergreen.V1.Types.FrontendModel -> ModelMigration Types.FrontendModel Types.FrontendMsg
frontendModel old =
    ModelUnchanged


backendModel : Evergreen.V1.Types.BackendModel -> ModelMigration Types.BackendModel Types.BackendMsg
backendModel old =
    ModelMigrated ( { message = old.message, count = 0 }, Cmd.none )


frontendMsg : Evergreen.V1.Types.FrontendMsg -> MsgMigration Types.FrontendMsg Types.FrontendMsg
frontendMsg old =
    MsgUnchanged


toBackend : Evergreen.V1.Types.ToBackend -> MsgMigration Types.ToBackend Types.BackendMsg
toBackend old =
    case old of
        Evergreen.V1.Types.NoOpToBackend ->
            MsgMigrated ( Types.NoOpToBackend, Cmd.none )


backendMsg : Evergreen.V1.Types.BackendMsg -> MsgMigration Types.BackendMsg Types.BackendMsg
backendMsg old =
    MsgUnchanged


toFrontend : Evergreen.V1.Types.ToFrontend -> MsgMigration Types.ToFrontend Types.FrontendMsg
toFrontend old =
    MsgOldValueIgnored
