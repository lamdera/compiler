{-# LANGUAGE OverloadedStrings #-}

module Lamdera.CLI (live, timeline, timelineArgs, timelineFlags, login, check, deploy, reset, update, annotate, eval, backend, format, app, status, keys, env, domain, domains, logs, events, metrics, appArgs, appFlags, statusFlags, keysArgs, keysFlags, envArgs, envFlags, domainsArgs, domainsFlags, logsFlags, eventsArgs, eventsFlags, metricsFlags) where

import Text.Read (readMaybe)
import qualified Text.PrettyPrint.ANSI.Leijen as P
import qualified Data.List as List

import Terminal hiding (args, app)
import Terminal.Helpers
import qualified Develop -- has Develop.run for live
import qualified Lamdera.CLI.Login
import qualified Lamdera.CLI.Check
import qualified Lamdera.CLI.Deploy
import qualified Lamdera.CLI.Reset
import qualified Lamdera.CLI.Update
import qualified Lamdera.CLI.Annotate
import qualified Lamdera.CLI.Interpreter
import qualified Lamdera.CLI.Backend
import qualified Lamdera.CLI.App
import qualified Lamdera.CLI.Env
import qualified Lamdera.CLI.Domains
import qualified Lamdera.CLI.Logs
import qualified Lamdera.CLI.Events
import qualified Lamdera.CLI.Keys
import qualified Lamdera.CLI.Timeline
import qualified Lamdera.Timeline
import qualified Data.Text as T
import Lamdera.CLI.Dashboard (appName_, int_, text_, verb, choice)
import Lamdera.CLI.Timeline (event_, path_)


live :: Terminal.Command
live =
  let
    summary =
      "Local development for full-stack Lamdera with live reload."

    details =
      "The `live` command starts a local server on your computer:"

    example =
      reflow
        "After running that command, you would have a server at <http://localhost:8000>\
        \ that helps with development. It emulates the Lamdera frontend/backend stack, \
        \ automatically reloads with state-restoration on changes to the project directory\
        \ and provides some UI utilities to help with development."

    liveFlags =
      flags Develop.Flags
        |-- flag "port" port_ "The port of the server (default: 8000)"
        |-- flag "bind" bind_ "The address to listen on (default: 127.0.0.1, only this computer). Use --bind=0.0.0.0 to open the app from other devices on your network, like your phone. The REPL, the file tools and the project's own files stay available only on this computer."
        |-- onOff "open" "Open a web browser to view the local server"
        |-- onOff "memory" "Keep the build artifacts and the sources only in memory between rebuilds, instead of writing elm-stuff on every rebuild and reading the sources from disk. elm-stuff is written on exit. (Either way `lamdera live` keeps what it built between rebuilds, reuses what did not change and sends hot patches; this only changes where it is kept.)"
        |-- onOff "serve" "Also share the app at a public https://<app>-<random>.lamdera.dev address while `lamdera live` runs, for anyone with the link (needs `lamdera login`). The address is the same each time you share the app from this computer. Visitors see a notice that the app runs on your computer before their first page, then share the backend with your own browser tabs; they get the app only: not the dev bar, the REPL, or the project's files."
        |-- onOff "serve-new" "Like --serve, with a new address for the app: the previous link stops working, and the new one stays the same from then on"
        |-- flag "app" appName_ "The app --serve shares, if not the one of this project's `lamdera` git remote"
  in
  Terminal.Command "live" (Common summary) details example noArgs liveFlags Develop.run


timeline :: Terminal.Command
timeline =
  let
    summary =
      "See what happened in the app `lamdera live` runs, without a browser: each msg with what it changed and sent, and the models after it."

    details =
      "The `timeline` command shows what happens in the app of a running `lamdera live`:"

    example =
      stack
        [ examples
            [ "lamdera timeline                         # the last 30 events, a line each"
            , "lamdera timeline --since a12 --msg Todo  # after event a12, with Todo in the msg's name"
            , "lamdera timeline --not Tick,GotTime      # without those"
            , "lamdera timeline show a12                # its value, what it changed, its Cmds"
            , "lamdera timeline model be.todos          # a part of the models now (a12 be.todos: after a12)"
            ]
        , reflow "An event is a letter and a number, a12: every page load (a tab, or a reload) is a run with its own letter, and a0 is its start. fe is the frontend model, be the backend model, which one of the tabs runs: with no page open, nothing runs."
        , reflow "A page keeps its last 500 events until it reloads, which it does after every edit (not in freeze mode)."
        , reflow "Right after an edit, an answer can still be of the code from before it. It says so while the app is compiled and until the page has the new code, but not in the first moment, before `lamdera live` has noticed the edit."
        , reflow "This opens a page from the terminal:"
        , examples [ T.unpack (Lamdera.Timeline.openCommand "http://localhost:8000") ]
        , reflow "Keep logs outside the project: lamdera live reloads the page when a file in it changes."
        , reflow "Values are cut to keep the output short: --full shows them whole."
        ]
  in
  Terminal.Command "timeline" (Common summary) details example timelineArgs timelineFlags Lamdera.CLI.Timeline.run


timelineArgs :: Args Lamdera.CLI.Timeline.Args
timelineArgs =
  oneOf
    [ require0 Lamdera.CLI.Timeline.List
    , require1 (const Lamdera.CLI.Timeline.List) (verb "list")
    , require2 (\_ event -> Lamdera.CLI.Timeline.Show event) (verb "show") event_
    , require1 (const (Lamdera.CLI.Timeline.Model Nothing Nothing)) (verb "model")
    , require2 (\_ event -> Lamdera.CLI.Timeline.Model (Just event) Nothing) (verb "model") event_
    , require2 (\_ path -> Lamdera.CLI.Timeline.Model Nothing (Just path)) (verb "model") path_
    , require3 (\_ event path -> Lamdera.CLI.Timeline.Model (Just event) (Just path)) (verb "model") event_ path_
    ]


timelineFlags :: Flags Lamdera.CLI.Timeline.Flags
timelineFlags =
  flags Lamdera.CLI.Timeline.Flags
    |-- onOff "full" "Values whole, however long they are."
    |-- flag "since" event_ "Only events after this one."
    |-- flag "run" (text_ "run" ["a"]) "Only this page load, by its letter. For model the default is the one that runs the backend."
    |-- flag "kind" (choice "kind" Lamdera.CLI.Timeline.kinds) "Only events of this kind: fe (a FrontendMsg), toFrontend, be (a BackendMsg), toBackend, rpc, set (lamdera live put another model there), or frontend and backend for both of each."
    |-- flag "msg" (text_ "msg name" ["Todo"]) "Only msgs with this in their constructor's name, in any case."
    |-- flag "not" (text_ "msg name" ["Tick", "Tick,GotTime"]) "Not the msgs with this in their name. Several with commas."
    |-- flag "limit" (int_ "number" ["30", "200"]) "How many lines to list, the last ones (default: 30). What a timer does is one line, and so are 3 or more events in a row that do the same."
    |-- flag "port" port_ "The port of the `lamdera live` (default: 8000)."


port_ :: Parser Int
port_ =
  Parser
    { _singular = "port"
    , _plural = "ports"
    , _parser = readMaybe
    , _suggest = \_ -> return []
    , _examples = \_ -> return ["3000","8000"]
    }


bind_ :: Parser String
bind_ =
  Parser
    { _singular = "address"
    , _plural = "addresses"
    , _parser = Just
    , _suggest = \_ -> return []
    , _examples = \_ -> return ["127.0.0.1","0.0.0.0"]
    }


login :: Terminal.Command
login =
  let
    summary =
      "Log in to the Lamdera CLI."

    details =
      "The `lamdera` command authenticates the Lamdera CLI."

    example =
      reflow
        "It will open the Dashboard to authenticate you and use the\
        \ established session for other CLI operations requiring Dashboard info."
  in
  Terminal.Command "login" (Common summary) details example noArgs noFlags Lamdera.CLI.Login.run


check :: Terminal.Command
check =
  let
    summary =
      "Compile and type-check against the deployed production app. \
      \Generates type snapshots and migrations if necessary."

    details =
      "The `check` command helps prepare Lamdera Elm projects for deployment:"

    example =
      reflow
        "It will compile the project and type-check migrations against the deployed production app. \
        \ It will generate type snapshots and migrations if necessary."

    checkFlags =
      flags Lamdera.CLI.Check.Flags
        |-- onOff "destructive-migration" "Generate a migration that will drop all production data when deployed, instead of the usual automatic migration generation."
        |-- onOff "force" "Force a production check for Evergreen, even if we're on a non main/master branch (i.e. a preview). You shouldn't be using this unless you know what you're doing."
        |-- onOff "destructive-migration-except-backend" "Generate a migration that migrates the BackendModel as usual, but resets the FrontendModel and ignores in-flight messages from the old version if their types changed, instead of generating migrations for them."
  in
  Terminal.Command "check" (Common summary) details example noArgs checkFlags Lamdera.CLI.Check.run


deploy :: Terminal.Command
deploy =
  let
    summary =
      "Deploy the app: `lamdera check`, then push to Lamdera. The way to deploy."

    details =
      "The `deploy` command deploys the app of the project you are in:"

    example =
      stack
        [ reflow
            "On the main or master branch it runs `lamdera check` (the next version and the\
            \ migrations it needs, against the deployed app) and, if that passes, pushes to\
            \ the `lamdera` git remote, which builds and deploys it. It is the same as\
            \ `lamdera check && git push lamdera main`."
        , reflow
            "On any other branch it creates or replaces a preview app named after the branch,\
            \ after asking."
        , reflow
            "New app? `lamdera app create <name>` creates it and sets up the remote; for an\
            \ existing app in a fresh clone, `lamdera app link <name>`. Pushing needs an SSH\
            \ key registered with Lamdera: `lamdera keys add`."
        ]
  in
  Terminal.Command "deploy" (Common summary) details example noArgs noFlags Lamdera.CLI.Deploy.run


reset :: Terminal.Command
reset =
  let
    summary =
      "Delete all compiler caches, useful for cache issues or new releases requiring it"

    details =
      "The `reset` command is equivalent to `rm -rf $ELM_HOME elm-stuff`"

    example =
      reflow
        "It will find the location of your configured ELM_HOME directory,\
        \ as well as your current project's elm-stuff cache, \
        \ and then attempt to remove them."
  in
  Terminal.Command "reset" (Common summary) details example noArgs noFlags Lamdera.CLI.Reset.run


update :: Terminal.Command
update =
  let
    summary =
      "Update the Lamdera compiler to the latest version if out of date."

    details =
      "The latest versions of the Lamdera compiler are available at https://dashboard.lamdera.app/docs/download"

    example =
      reflow
        "It will find the latest lamdera binary version, download it, and replace itself."

    updateFlags =
      flags Lamdera.CLI.Update.Flags
        |-- onOff "force" "Force update to the latest published version, regardless of what version is installed currently."
  in
  Terminal.Command "update" (Common summary) details example noArgs updateFlags Lamdera.CLI.Update.run


annotate :: Terminal.Command
annotate =
  let
    summary =
      "Lookup and print out the type annotation for the given file:expression."

    details =
      "The project should compile successfully before this command works consistently."

    example =
      reflow
        "It will attempt to load the artifacts cache for the given filename, and then \
        \ attempt to load the inferred annotation and display it as text."

    args =
      oneOf
        [ require2 Lamdera.CLI.Annotate.Args elmFile Lamdera.CLI.Annotate.expressionName
        ]
  in
  Terminal.Command "annotate" (Common summary) details example args noFlags Lamdera.CLI.Annotate.run


eval :: Terminal.Command
eval =
  let
    summary =
      "Lookup and evaluate the given file:expression."

    details =
      "This uses a native interpreter for Elm, implemented in Haskell."

    example =
      reflow
        "It will attempt to find the given filename:expression, and then evaluate it \
        \ until it is fully reduced to a value."

    args =
      oneOf
        [ require2 Lamdera.CLI.Interpreter.Args elmFile Lamdera.CLI.Interpreter.expressionName
        ]
  in
  Terminal.Command "eval" (Common summary) details example args noFlags Lamdera.CLI.Interpreter.run


backend :: Terminal.Command
backend =
  let
    summary =
      "Access the backend model."

    details =
      "The `backend` command gives you access to the backend model of the `lamdera live` session."

    example =
      stack
        [ "It evaluates the given expression (see below) and returns its value."
        , "In the expression, you can access the backend model under the name `model`."
        , reflow
            "The variable `model` contains the backend model of the current `lamdera live` session. \
            \ If the `lamdera live` server is not running, \
            \ it contains the saved backend model of the last `lamdera live` session."
        ]

    backendFlags =
      flags Lamdera.CLI.Backend.Flags
        |-- flag "eval" expression "The expression to evaluate (default: `model`)."
        |-- flag "import" Lamdera.CLI.Backend.importParser
              "Additional module imports used when evaluating the expression.\
              \ For the allowed syntax, see the Lamdera documentation.\
              \ Examples are 'Dict' or 'Dict, Set as S exposing (size)'."
        |-- onOff "repl" "Start a REPL session instead of evaluating a single expression."
        |-- flag "port" port_ "The port of the `lamdera live` server (default: 8000)."
        |-- onOff "no-colors" "Disable colors in the output. This can help if your terminal uses a non-standard color scheme that makes values hard to read."
        |-- flag "interpreter" interpreter "Path to an alternative JavaScript interpreter, such as `node` or `nodejs`."
  in
  Terminal.Command "backend" (Common summary) details example noArgs backendFlags Lamdera.CLI.Backend.run


interpreter :: Parser String
interpreter =
  Parser
    { _singular = "interpreter"
    , _plural = "interpreters"
    , _parser = Just
    , _suggest = \_ -> return []
    , _examples = \_ -> return ["node","nodejs"]
    }


expression :: Parser String
expression =
  Parser
    { _singular = "expression"
    , _plural = "expressions"
    , _parser = Just
    , _suggest = \_ -> return []
    , _examples = \_ -> return ["model","Debug.toString model"]
    }



-- FORMAT
-- @LAMDERA Stub - intercepted in Terminal.hs


format :: Terminal.Command
format =
  let
    summary =
      "Format Elm source files."

    details =
      "The `format` command is proxied to the embedded copy of elm-format."

    example =
      reflow "See elm-format documentation at <https://github.com/avh4/elm-format>"
  in
  Terminal.Command "format" (Common summary) details example noArgs noFlags (\_ _ -> return ())



-- APP MANAGEMENT
-- @LAMDERA the dashboard's app management from the CLI (Lamdera.CLI.Dashboard)


appFlagHelp, jsonFlagHelp, yesFlagHelp :: String
appFlagHelp = "The app to act on (default: the app of the `lamdera` git remote of the project in the current directory)."
jsonFlagHelp = "Print only the result, as JSON on stdout (errors as {\"error\": \"...\"} with exit code 1). For scripts and agents."
yesFlagHelp = "Do it without asking. Needed for destructive operations when there is no terminal to ask on, or with --json."


commonNote :: P.Doc
commonNote =
  reflow
    "The commands about an app (app, status, env, domain, logs, events, metrics) take --app NAME \
    \ (default: the app of the project you are in), and they all take --json (machine readable output). \
    \ They need a CLI session: run `lamdera login` first."


examples :: [String] -> P.Doc
examples lines_ =
  P.indent 4 $ P.green $ P.vcat $ fmap P.text lines_


app :: Terminal.Command
app =
  let
    summary =
      "Create, link, list, move and delete your Lamdera apps, and change their plan."

    details =
      "The `app` command manages your Lamdera apps, like the dashboard does:"

    example =
      stack
        [ examples
            [ "lamdera app list                  # all your apps"
            , "lamdera app create my-app --plan hobby"
            , "lamdera app link my-app           # an existing app, in a fresh clone"
            , "lamdera app plan professional     # change this app's plan"
            , "lamdera app move my-team          # to a team (or `personal`)"
            , "lamdera app delete --app my-app --yes"
            , "lamdera app                       # this app, the same as `lamdera status`"
            ]
        , reflow "`create` and `link` add the `lamdera` git remote to the git repository you are in (not one that is already there for another app), and check that this machine can push to it: then `lamdera deploy` deploys. Pushing needs an SSH key registered with Lamdera, see `lamdera keys`."
        , reflow "`app delete` deletes the app and all its data for good: it asks you to type the app's name, or needs --yes."
        , commonNote
        ]
  in
  Terminal.Command "app" (Common summary) details example appArgs appFlags Lamdera.CLI.App.run


appArgs :: Args Lamdera.CLI.App.Args
appArgs =
  oneOf
    [ require0 Lamdera.CLI.App.Info
    , require1 (const Lamdera.CLI.App.Info) (verb "info")
    , require1 (const Lamdera.CLI.App.List) (verb "list")
    , require2 (\_ name -> Lamdera.CLI.App.Create name) (verb "create") appName_
    , require2 (\_ name -> Lamdera.CLI.App.Link name) (verb "link") appName_
    , require2 (\_ team -> Lamdera.CLI.App.Move team) (verb "move") (text_ "team id" ["my-team", "personal"])
    , require1 (const Lamdera.CLI.App.Delete) (verb "delete")
    , require2 (\_ plan -> Lamdera.CLI.App.Plan plan) (verb "plan") (choice "plan" Lamdera.CLI.App.plans)
    ]


appFlags :: Flags Lamdera.CLI.App.Flags
appFlags =
  flags Lamdera.CLI.App.Flags
    |-- flag "app" appName_ appFlagHelp
    |-- onOff "json" jsonFlagHelp
    |-- onOff "yes" yesFlagHelp
    |-- flag "team" (text_ "team id" ["my-team"]) "`app create`: create the app in this team instead of your own account."
    |-- flag "plan" (choice "plan" Lamdera.CLI.App.plans) "`app create`: the plan to start on (default: free)."


status :: Terminal.Command
status =
  let
    summary =
      "Show the app: its plan, version, deploys, domains and git remote."

    details =
      "The `status` command shows a Lamdera app, the one of the project you are in by default:"

    example =
      stack
        [ examples
            [ "lamdera status                     # the app of the project you are in"
            , "lamdera status --app my-app --json"
            ]
        , commonNote
        ]
  in
  Terminal.Command "status" (Common summary) details example noArgs statusFlags (\() appFlags_ -> Lamdera.CLI.App.run Lamdera.CLI.App.Info appFlags_)


statusFlags :: Flags Lamdera.CLI.App.Flags
statusFlags =
  flags (\app_ json -> Lamdera.CLI.App.Flags app_ json False Nothing Nothing)
    |-- flag "app" appName_ appFlagHelp
    |-- onOff "json" jsonFlagHelp


keys :: Terminal.Command
keys =
  let
    summary =
      "Manage the SSH keys `git push` (and so `lamdera deploy`) authenticates with."

    details =
      "The `keys` command manages the SSH public keys of your Lamdera account, like the dashboard's Account page:"

    example =
      stack
        [ examples
            [ "lamdera keys                             # list them"
            , "lamdera keys add                         # this machine's key, ~/.ssh/id_ed25519.pub or the like"
            , "lamdera keys add ~/.ssh/work.pub --name work-laptop"
            , "lamdera keys remove work-laptop --yes"
            ]
        , reflow "`keys add` without a file adds the one default public key there is (~/.ssh/id_ed25519.pub, id_ecdsa.pub or id_rsa.pub); with several it asks which. Only public keys (.pub) are sent: a private key is refused. A key is named after its comment unless you pass --name. `keys remove` takes the name `lamdera keys` shows (or the key's fingerprint)."
        , reflow "They need a CLI session: run `lamdera login` first. --json prints the result as JSON."
        ]
  in
  Terminal.Command "keys" (Common summary) details example keysArgs keysFlags Lamdera.CLI.Keys.run


keysArgs :: Args Lamdera.CLI.Keys.Args
keysArgs =
  oneOf
    [ require0 Lamdera.CLI.Keys.List
    , require1 (const Lamdera.CLI.Keys.List) (verb "list")
    , require1 (const (Lamdera.CLI.Keys.Add Nothing)) (verb "add")
    , require2 (\_ file -> Lamdera.CLI.Keys.Add (Just file)) (verb "add") (text_ "public key file" ["~/.ssh/id_ed25519.pub"])
    , require2 (\_ name -> Lamdera.CLI.Keys.Remove name) (verb "remove") (text_ "key name" ["work-laptop"])
    ]


keysFlags :: Flags Lamdera.CLI.Keys.Flags
keysFlags =
  flags Lamdera.CLI.Keys.Flags
    |-- onOff "json" jsonFlagHelp
    |-- onOff "yes" yesFlagHelp
    |-- flag "name" (text_ "key name" ["work-laptop"]) "`keys add`: the name to give the key (default: its comment, like you@computer)."


env :: Terminal.Command
env =
  let
    summary =
      "Manage the app's environment variables (read in your code through `Env`)."

    details =
      "The `env` command manages the environment variables of a Lamdera app:"

    example =
      stack
        [ examples
            [ "lamdera env                                   # list them"
            , "lamdera env set stripeKey sk_live_123 --secret"
            , "lamdera env set greeting Hello --redeploy     # and deploy, if the app uses it"
            , "lamdera env remove greeting --yes"
            ]
        , reflow "Values are compiled into the app, so a new value of a variable the app uses takes effect with the next deploy: --redeploy deploys right away. A variable the app uses cannot be removed."
        , commonNote
        ]
  in
  Terminal.Command "env" (Common summary) details example envArgs envFlags Lamdera.CLI.Env.run


envArgs :: Args Lamdera.CLI.Env.Args
envArgs =
  oneOf
    [ require0 Lamdera.CLI.Env.List
    , require1 (const Lamdera.CLI.Env.List) (verb "list")
    , require3 (\_ name value -> Lamdera.CLI.Env.Set name value) (verb "set") (text_ "name" ["stripeKey"]) (text_ "value" ["sk_live_123"])
    , require2 (\_ name -> Lamdera.CLI.Env.Remove name) (verb "remove") (text_ "name" ["stripeKey"])
    ]


envFlags :: Flags Lamdera.CLI.Env.Flags
envFlags =
  flags Lamdera.CLI.Env.Flags
    |-- flag "app" appName_ appFlagHelp
    |-- onOff "json" jsonFlagHelp
    |-- onOff "yes" yesFlagHelp
    |-- onOff "secret" "`env set`: hide the value in the dashboard and in listings."
    |-- onOff "redeploy" "`env set`: deploy the app with the new value now, if the app uses it."


domain :: Terminal.Command
domain =
  domainNamed "domain"


{-| The old name of `domain`, still understood. -}
domains :: Terminal.Command
domains =
  domainNamed "domains"


domainNamed :: String -> Terminal.Command
domainNamed name =
  let
    summary =
      "Manage the app's custom domains."

    details =
      "The `domain` command manages the custom domains of a Lamdera app:"

    example =
      stack
        [ examples
            [ "lamdera domain                     # list them, with their status"
            , "lamdera domain add example.com     # then point example.com at the app as shown"
            , "lamdera domain remove example.com --yes"
            ]
        , reflow "A domain is active once its DNS points at the app and its certificate is issued: `add` tells you which DNS record to create, and `domain` shows how far along it is. Custom domains are part of the Professional plan."
        , commonNote
        ]
  in
  Terminal.Command name (Common summary) details example domainsArgs domainsFlags Lamdera.CLI.Domains.run


domainsArgs :: Args Lamdera.CLI.Domains.Args
domainsArgs =
  oneOf
    [ require0 Lamdera.CLI.Domains.List
    , require1 (const Lamdera.CLI.Domains.List) (verb "list")
    , require2 (\_ name -> Lamdera.CLI.Domains.Add name) (verb "add") (text_ "domain" ["example.com"])
    , require2 (\_ name -> Lamdera.CLI.Domains.Remove name) (verb "remove") (text_ "domain" ["example.com"])
    ]


domainsFlags :: Flags Lamdera.CLI.Domains.Flags
domainsFlags =
  flags Lamdera.CLI.Domains.Flags
    |-- flag "app" appName_ appFlagHelp
    |-- onOff "json" jsonFlagHelp
    |-- onOff "yes" yesFlagHelp


logs :: Terminal.Command
logs =
  let
    summary =
      "Show the app's log."

    details =
      "The `logs` command shows the log of a deployed Lamdera app:"

    example =
      stack
        [ examples
            [ "lamdera logs                     # the last 100 lines"
            , "lamdera logs --lines 500 --grep error"
            , "lamdera logs --msg 48213         # what msg #48213 logged (see `lamdera events`)"
            , "lamdera logs --follow            # keep showing new lines"
            ]
        , reflow "Lines a msg logged are tagged with the msg's event id, `#N`: `lamdera events show N` shows the msg itself."
        , commonNote
        ]
  in
  Terminal.Command "logs" (Common summary) details example noArgs logsFlags Lamdera.CLI.Logs.run


logsFlags :: Flags Lamdera.CLI.Logs.Flags
logsFlags =
  flags Lamdera.CLI.Logs.Flags
    |-- flag "app" appName_ appFlagHelp
    |-- onOff "json" jsonFlagHelp
    |-- flag "lines" (int_ "number" ["100", "1000"]) "How many log records to show (default: 100)."
    |-- onOff "head" "Show the oldest records instead of the newest."
    |-- flag "grep" (text_ "text" ["error"]) "Only records containing this text (case insensitive)."
    |-- flag "msg" (int_ "event id" ["48213"]) "Only what the msg with this event id logged."
    |-- onOff "follow" "Keep showing new records as they are logged (every 2 seconds) until Ctrl-C."


events :: Terminal.Command
events =
  let
    summary =
      "Browse the app's msg events: what came in, how long it took, what it logged."

    details =
      "The `events` command browses the msg event log of a deployed Lamdera app:"

    example =
      stack
        [ examples
            [ "lamdera events                          # the latest 50"
            , "lamdera events --kind ToBackend --name AddTodo"
            , "lamdera events --min-duration 100       # slower than 100ms"
            , "lamdera events show 48213               # its decoded value and log lines"
            ]
        , reflow "Kinds: ToBackend, BackendMsg, ToFrontend, Connect, Disconnect, RPC, Upgrade, Restore, Snapshot, CodecFailure, Failure. Msg names and values are shown for versions deployed with a compiler that writes a wire schema (1.5.1 and later)."
        , reflow "Counts, timings and failures by msg: `lamdera metrics`."
        , commonNote
        ]
  in
  Terminal.Command "events" (Common summary) details example eventsArgs eventsFlags Lamdera.CLI.Events.run


eventsArgs :: Args Lamdera.CLI.Events.Args
eventsArgs =
  oneOf
    [ require0 Lamdera.CLI.Events.List
    , require1 (const Lamdera.CLI.Events.List) (verb "list")
    , require2 (\_ n -> Lamdera.CLI.Events.Show n) (verb "show") (int_ "event id" ["48213"])
    ]


eventsFlags :: Flags Lamdera.CLI.Events.Flags
eventsFlags =
  -- no --window: that is `lamdera metrics`
  flags (\app_ json limit before kind name minDuration -> Lamdera.CLI.Events.Flags app_ json limit before kind name minDuration Nothing)
    |-- flag "app" appName_ appFlagHelp
    |-- onOff "json" jsonFlagHelp
    |-- flag "limit" (int_ "number" ["50", "200"]) "How many events to list (default: 50, at most 200)."
    |-- flag "before" (int_ "event id" ["48213"]) "List the events older than this one (for paging back)."
    |-- flag "kind" (text_ "kind" ["ToBackend", "BackendMsg"]) "Only events of this kind."
    |-- flag "name" (text_ "msg name" ["AddTodo"]) "Only msgs with this constructor name."
    |-- flag "min-duration" (int_ "milliseconds" ["100"]) "Only events that took at least this long."


metrics :: Terminal.Command
metrics =
  let
    summary =
      "Show the app's msg metrics: counts, timings and failures by msg."

    details =
      "The `metrics` command shows what a deployed Lamdera app has been doing:"

    example =
      stack
        [ examples
            [ "lamdera metrics                  # the last hour"
            , "lamdera metrics --window 24h     # or 7d"
            ]
        , reflow "Connections, events per minute, and for each msg its count, average, p95 and slowest duration and errors, then the recent failures. The events themselves: `lamdera events`."
        , commonNote
        ]
  in
  Terminal.Command "metrics" (Common summary) details example noArgs metricsFlags (\() metricsFlags_ -> Lamdera.CLI.Events.run Lamdera.CLI.Events.Metrics metricsFlags_)


metricsFlags :: Flags Lamdera.CLI.Events.Flags
metricsFlags =
  flags (\app_ json window -> Lamdera.CLI.Events.Flags app_ json Nothing Nothing Nothing Nothing Nothing window)
    |-- flag "app" appName_ appFlagHelp
    |-- onOff "json" jsonFlagHelp
    |-- flag "window" (choice "window" Lamdera.CLI.Events.windows) "The time window, 1h, 24h or 7d (default: 1h)."


-- HELPERS


stack :: [P.Doc] -> P.Doc
stack docs =
  P.vcat $ List.intersperse "" docs


reflow :: String -> P.Doc
reflow string =
  P.fillSep $ map P.text $ words string