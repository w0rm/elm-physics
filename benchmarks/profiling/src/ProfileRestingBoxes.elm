port module ProfileRestingBoxes exposing (main)

{-| Headless full-scene benchmark. It keeps a resting 5×5×5 box pile awake,
steps it synchronously, and reports timing-independent behavior metrics through
a port. The runner measures the synchronous initialization around this work.
-}

import Block3d
import Dict exposing (Dict)
import Frame3d
import Length
import Mass
import Physics exposing (Body, Config)
import Physics.Material as Material
import Plane3d
import Point3d
import Speed
import Vector3d


type alias Stats =
    { checksum : Float
    , residualSpeed : Float
    , pairs : Float
    , contactPoints : Float
    , meanDrift : Float
    , maxDrift : Float
    , meanHorizDrift : Float
    , pathPerBody : Float
    }


type alias Position =
    { x : Float, y : Float, z : Float }


port result : Stats -> Cmd msg


main : Program Int () msg
main =
    Platform.worker
        { init = \steps -> ( (), result (run steps) )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


boxesPerDimension : Float
boxesPerDimension =
    5


dynamicCount : Float
dynamicCount =
    boxesPerDimension * boxesPerDimension * boxesPerDimension


statisticsWindow : Int
statisticsWindow =
    300


configWith : Physics.Contacts Int -> Config Int
configWith contacts =
    let
        base =
            Physics.onEarth
    in
    { gravity = base.gravity
    , duration = base.duration
    , solverIterations = base.solverIterations
    , contacts = contacts
    , constrain = base.constrain
    , collide = base.collide
    }


run : Int -> Stats
run requestedSteps =
    let
        steps =
            max 0 requestedSteps

        measuredSteps =
            min statisticsWindow steps

        initialPositions =
            positionsOf initialBodies

        ( contacts, bodies, checksum ) =
            loop (steps - measuredSteps) Physics.emptyContacts initialBodies 0
    in
    loopStats measuredSteps
        measuredSteps
        contacts
        bodies
        (positionsOf bodies)
        initialPositions
        checksum
        0
        0
        0
        0
        0


loop : Int -> Physics.Contacts Int -> List ( Int, Body ) -> Float -> ( Physics.Contacts Int, List ( Int, Body ), Float )
loop remaining contacts bodies checksum =
    if remaining <= 0 then
        ( contacts, bodies, checksum )

    else
        let
            ( newBodies, newContacts ) =
                Physics.simulate (configWith contacts) (wakeAll bodies)
        in
        loop (remaining - 1) newContacts newBodies (sumZ newBodies checksum)


loopStats : Int -> Int -> Physics.Contacts Int -> List ( Int, Body ) -> Dict Int Position -> Dict Int Position -> Float -> Float -> Float -> Float -> Float -> Float -> Stats
loopStats remaining measuredSteps contacts bodies previousPositions initialPositions checksum speedSum speedCount pairSum pointSum pathSum =
    if remaining <= 0 then
        let
            ( driftSum, maxDrift, horizontalSum ) =
                drift bodies initialPositions 0 0 0

            divisor =
                toFloat measuredSteps
        in
        { checksum = checksum
        , residualSpeed =
            if speedCount > 0 then
                speedSum / speedCount

            else
                0
        , pairs =
            if measuredSteps > 0 then
                pairSum / divisor

            else
                0
        , contactPoints =
            if measuredSteps > 0 then
                pointSum / divisor

            else
                0
        , meanDrift = driftSum / dynamicCount
        , maxDrift = maxDrift
        , meanHorizDrift = horizontalSum / dynamicCount
        , pathPerBody = pathSum / dynamicCount
        }

    else
        let
            ( newBodies, newContacts ) =
                Physics.simulate (configWith contacts) (wakeAll bodies)

            contactPairs =
                Physics.contactPoints (\_ _ -> True) newContacts

            ( framePairs, framePoints ) =
                countContacts contactPairs 0 0

            ( frameSpeed, frameSpeedCount ) =
                speeds newBodies 0 0
        in
        loopStats (remaining - 1)
            measuredSteps
            newContacts
            newBodies
            (positionsOf newBodies)
            initialPositions
            (sumZ newBodies checksum)
            (speedSum + frameSpeed)
            (speedCount + frameSpeedCount)
            (pairSum + toFloat framePairs)
            (pointSum + toFloat framePoints)
            (pathSum + frameDelta newBodies previousPositions 0)


wakeAll : List ( Int, Body ) -> List ( Int, Body )
wakeAll bodies =
    List.reverse (wakeAllHelp bodies [])


wakeAllHelp : List ( Int, Body ) -> List ( Int, Body ) -> List ( Int, Body )
wakeAllHelp bodies reversed =
    case bodies of
        [] ->
            reversed

        ( id, body ) :: rest ->
            wakeAllHelp rest (( id, Physics.wake body ) :: reversed)


countContacts : List ( Int, Int, List a ) -> Int -> Int -> ( Int, Int )
countContacts pairs pairCount pointCount =
    case pairs of
        [] ->
            ( pairCount, pointCount )

        ( _, _, points ) :: rest ->
            countContacts rest (pairCount + 1) (countList points pointCount)


countList : List a -> Int -> Int
countList values count =
    case values of
        [] ->
            count

        _ :: rest ->
            countList rest (count + 1)


speeds : List ( Int, Body ) -> Float -> Float -> ( Float, Float )
speeds bodies speedSum speedCount =
    case bodies of
        [] ->
            ( speedSum, speedCount )

        ( id, body ) :: rest ->
            if id == 0 then
                speeds rest speedSum speedCount

            else
                speeds rest
                    (speedSum + Speed.inMetersPerSecond (Vector3d.length (Physics.velocity body)))
                    (speedCount + 1)


position : Body -> Position
position body =
    let
        point =
            Physics.originPoint body
    in
    { x = Length.inMeters (Point3d.xCoordinate point)
    , y = Length.inMeters (Point3d.yCoordinate point)
    , z = Length.inMeters (Point3d.zCoordinate point)
    }


positionsOf : List ( Int, Body ) -> Dict Int Position
positionsOf bodies =
    Dict.fromList (positionsOfHelp bodies [])


positionsOfHelp : List ( Int, Body ) -> List ( Int, Position ) -> List ( Int, Position )
positionsOfHelp bodies entries =
    case bodies of
        [] ->
            entries

        ( id, body ) :: rest ->
            positionsOfHelp rest (( id, position body ) :: entries)


frameDelta : List ( Int, Body ) -> Dict Int Position -> Float -> Float
frameDelta bodies previousPositions total =
    case bodies of
        [] ->
            total

        ( id, body ) :: rest ->
            if id == 0 then
                frameDelta rest previousPositions total

            else
                case Dict.get id previousPositions of
                    Just previous ->
                        let
                            current =
                                position body

                            dx =
                                current.x - previous.x

                            dy =
                                current.y - previous.y

                            dz =
                                current.z - previous.z
                        in
                        frameDelta rest previousPositions (total + sqrt (dx * dx + dy * dy + dz * dz))

                    Nothing ->
                        frameDelta rest previousPositions total


drift : List ( Int, Body ) -> Dict Int Position -> Float -> Float -> Float -> ( Float, Float, Float )
drift bodies initialPositions total maximum horizontalTotal =
    case bodies of
        [] ->
            ( total, maximum, horizontalTotal )

        ( id, body ) :: rest ->
            if id == 0 then
                drift rest initialPositions total maximum horizontalTotal

            else
                case Dict.get id initialPositions of
                    Just initial ->
                        let
                            current =
                                position body

                            dx =
                                current.x - initial.x

                            dy =
                                current.y - initial.y

                            dz =
                                current.z - initial.z

                            horizontal =
                                sqrt (dx * dx + dy * dy)

                            distance =
                                sqrt (dx * dx + dy * dy + dz * dz)

                            newMaximum =
                                if distance - maximum > 0 then
                                    distance

                                else
                                    maximum
                        in
                        drift rest initialPositions (total + distance) newMaximum (horizontalTotal + horizontal)

                    Nothing ->
                        drift rest initialPositions total maximum horizontalTotal


sumZ : List ( Int, Body ) -> Float -> Float
sumZ bodies total =
    case bodies of
        [] ->
            total

        ( _, body ) :: rest ->
            sumZ rest (total + Length.inMeters (Point3d.zCoordinate (Physics.originPoint body)))


initialBodies : List ( Int, Body )
initialBodies =
    let
        floorBody =
            Physics.plane Plane3d.xy Material.wood

        dimensions =
            List.map toFloat (List.range 0 (round boxesPerDimension - 1))

        distance =
            1

        block3d =
            Block3d.centeredOn
                Frame3d.atOrigin
                ( Length.meters 1, Length.meters 1, Length.meters 1 )

        boxBody =
            Physics.block block3d Material.wood
                |> Physics.scaleMassTo (Mass.kilograms 5)

        boxes =
            List.indexedMap
                (\index ( x, y, z ) ->
                    ( index + 1
                    , boxBody
                        |> Physics.moveTo
                            (Point3d.meters
                                ((x - (boxesPerDimension - 1) / 2) * distance)
                                ((y - (boxesPerDimension - 1) / 2) * distance)
                                ((z + 0.5) * distance)
                            )
                    )
                )
                (List.concatMap
                    (\x ->
                        List.concatMap
                            (\y -> List.map (\z -> ( x, y, z )) dimensions)
                            dimensions
                    )
                    dimensions
                )
    in
    ( 0, floorBody ) :: boxes
