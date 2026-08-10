module AssignIds exposing (main)

{-| Benchmarks the current ID-assignment pass used by `Physics.simulate`.

The scenarios cover the steady-state path, first insertion, gap reuse, duplicate
repair, and the mixed case. Historical implementations belong in version
control rather than as duplicated benchmark code that can drift from `Body`.

-}

import Benchmark exposing (Benchmark, describe)
import Benchmark.Runner exposing (BenchmarkProgram, program)
import Internal.AssignIds
import Internal.Body as InternalBody
import Internal.Material as Material
import Internal.Vector3 as Vec3
import Physics.Types as Types exposing (Body(..))


main : BenchmarkProgram
main =
    program <|
        describe "AssignIds"
            [ scenario "stable" stableInput
            , scenario "all new" allNewInput
            , scenario "with gaps" withGapsInput
            , scenario "with duplicates" withDupsInput
            , scenario "duplicates and new" withDupsAndNewInput
            ]


scenario : String -> List ( Int, Body ) -> Benchmark
scenario name input =
    Benchmark.benchmark name (\_ -> Internal.AssignIds.assignIds input)


bodyTemplate : InternalBody.Body
bodyTemplate =
    InternalBody.pointMass Vec3.zero 1 Material.wood


bodyWithId : Int -> Body
bodyWithId id =
    let
        body =
            bodyTemplate
    in
    Types.Body
        { id = id
        , kindInt = body.kindInt
        , transform3d = body.transform3d
        , centerOfMassTransform3d = body.centerOfMassTransform3d
        , velocity = body.velocity
        , angularVelocity = body.angularVelocity
        , mass = body.mass
        , geometry = body.geometry
        , worldShapesWithMaterials = body.worldShapesWithMaterials
        , force = body.force
        , torque = body.torque
        , linearDamping = body.linearDamping
        , angularDamping = body.angularDamping
        , invMass = body.invMass
        , invInertia = body.invInertia
        , invInertiaWorld = body.invInertiaWorld
        , linearLock = body.linearLock
        , angularLock = body.angularLock
        , sleepTime = body.sleepTime
        }


stableInput : List ( Int, Body )
stableInput =
    List.map (\i -> ( i, bodyWithId i )) (List.range 0 124)


allNewInput : List ( Int, Body )
allNewInput =
    List.map (\i -> ( i, bodyWithId -1 )) (List.range 0 124)


withGapsInput : List ( Int, Body )
withGapsInput =
    List.map (\i -> ( 200 + i, bodyWithId -1 )) (List.range 0 61)
        ++ List.map (\i -> ( 2 * i, bodyWithId (2 * i) )) (List.range 0 62)


withDupsInput : List ( Int, Body )
withDupsInput =
    List.map (\i -> ( i, bodyWithId i )) (List.range 0 104)
        ++ List.map (\i -> ( 200 + i, bodyWithId i )) (List.range 0 19)


withDupsAndNewInput : List ( Int, Body )
withDupsAndNewInput =
    List.map (\i -> ( 300 + i, bodyWithId i )) (List.range 0 19)
        ++ List.map (\i -> ( 200 + i, bodyWithId -1 )) (List.range 0 19)
        ++ List.map (\i -> ( i, bodyWithId i )) (List.range 0 84)
