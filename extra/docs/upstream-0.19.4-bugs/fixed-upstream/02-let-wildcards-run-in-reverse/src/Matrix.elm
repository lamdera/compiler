module Matrix exposing (main)


log : String -> a -> a
log =
    Debug.log


sscce : ()
sscce =
    let
        _ =
            log "A1 wildcard a" ()

        _ =
            log "A2 wildcard b" ()

        _ =
            log "A3 wildcard c" ()

        x =
            log "A4 named x" ()
    in
    ()


mixed : ()
mixed =
    let
        _ =
            log "B1 wildcard" ()

        zed =
            log "B2 named zed" ()

        ( t1, t2 ) =
            log "B3 tuple" ( 1, 2 )

        alpha =
            log "B4 named alpha" ()

        { fa, fb } =
            log "B5 record" { fa = 1, fb = 2 }

        _ =
            log "B6 wildcard" ()
    in
    ()


twelve : ()
twelve =
    let
        _ = log "C01" ()
        _ = log "C02" ()
        _ = log "C03" ()
        _ = log "C04" ()
        _ = log "C05" ()
        _ = log "C06" ()
        _ = log "C07" ()
        _ = log "C08" ()
        _ = log "C09" ()
        _ = log "C10" ()
        _ = log "C11" ()
        _ = log "C12" ()
    in
    ()


destructuresOnly : ()
destructuresOnly =
    let
        ( a, b ) =
            log "D1 tuple" ( 1, 2 )

        { r } =
            log "D2 record" { r = 3 }

        ( c, _ ) =
            log "D3 tuple" ( 4, 5 )

        _ =
            log "D4 wildcard" ()
    in
    ()


nested : ()
nested =
    let
        _ =
            log "E1 outer first" ()

        inner =
            let
                _ =
                    log "E2 inner binding first" ()

                ( p, q ) =
                    log "E3 inner binding tuple" ( 1, 2 )

                _ =
                    log "E4 inner binding last" ()
            in
            p

        _ =
            log "E5 outer last" ()
    in
    let
        _ =
            log "E6 body let first" ()

        _ =
            log "E7 body let second" ()
    in
    ()


inLambda : () -> ()
inLambda u =
    let
        _ =
            log "F1 lambda first" u

        ( m, n ) =
            log "F2 lambda tuple" ( 1, 2 )

        _ =
            log "F3 lambda last" u
    in
    ()


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( List.foldl (\_ acc -> acc) () [ sscce, mixed, twelve, destructuresOnly, nested, inLambda () ], Cmd.none )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
