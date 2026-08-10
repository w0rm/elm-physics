module SphereConvex exposing (main)

import Benchmark exposing (Benchmark, describe)
import Benchmark.Runner exposing (BenchmarkProgram, program)
import Collision.SphereConvex
import Fixtures.Convex
import Fixtures.NarrowPhase
import Internal.Contact exposing (Contact)
import Internal.Transform3d as Transform3d
import Internal.Vector3 exposing (Vec3)
import Shapes.Convex as Convex exposing (Convex)
import Shapes.Sphere as Sphere exposing (Sphere)


main : BenchmarkProgram
main =
    program suite


suite : Benchmark
suite =
    let
        center =
            { x = 0, y = 0, z = 7 }

        radius =
            5

        placedSphere =
            Sphere.placeIn (Transform3d.atPoint center) (Sphere.atOrigin radius)

        boxSize =
            2

        boxHull =
            Convex.fromBlock boxSize boxSize boxSize

        boxPositions =
            List.map Tuple.first
                (Fixtures.NarrowPhase.sphereContactBoxPositions center radius boxSize)

        boxFarPositions =
            List.map Tuple.first
                (Fixtures.NarrowPhase.sphereContactBoxPositions center (radius * 2) boxSize)

        octoHalfExtent =
            3

        octoHull =
            Fixtures.Convex.octoHull octoHalfExtent

        octoPositions =
            List.map Tuple.first
                (Fixtures.NarrowPhase.sphereContactOctohedronPositions center radius octoHalfExtent)

        octoFarPositions =
            List.map Tuple.first
                (Fixtures.NarrowPhase.sphereContactOctohedronPositions center (radius * 2) octoHalfExtent)
    in
    describe "SphereConvex"
        [ positionsBenchmark "box colliding" placedSphere boxHull boxPositions
        , positionsBenchmark "box separated" placedSphere boxHull boxFarPositions
        , positionsBenchmark "octahedron colliding" placedSphere octoHull octoPositions
        , positionsBenchmark "octahedron separated" placedSphere octoHull octoFarPositions
        ]


positionsBenchmark : String -> Sphere -> Convex -> List Vec3 -> Benchmark
positionsBenchmark name sphere hull positions =
    Benchmark.compare name
        "baseline placeholder"
        (\_ ->
            -- Replace with the baseline implementation under test.
            addAtPositions sphere hull positions []
        )
        "latest code"
        (\_ -> addAtPositions sphere hull positions [])


addAtPositions : Sphere -> Convex -> List Vec3 -> List Contact -> List Contact
addAtPositions sphere hull positions contacts =
    case positions of
        [] ->
            contacts

        position :: rest ->
            addAtPositions sphere
                hull
                rest
                (Collision.SphereConvex.addContacts 0
                    identity
                    sphere
                    (Convex.placeIn (Transform3d.atPoint position) hull)
                    contacts
                )
