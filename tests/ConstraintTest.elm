module ConstraintTest exposing (suite)

{-| End-to-end accuracy tests for the constraint (joint) solver: pivots must
not drift apart, hinge axes must stay aligned under sustained gravity load,
and statically loaded joints must settle to rest.
-}

import Angle
import AngularSpeed
import Axis3d
import Block3d
import Direction3d
import Expect
import Frame3d
import Length
import Mass
import Physics exposing (Body, onEarth)
import Physics.Constraint as Constraint exposing (Constraint)
import Physics.Material as Material
import Physics.Shape as Shape
import Point3d exposing (Point3d)
import Speed
import Test exposing (Test, describe, test)
import Vector3d


{-| A small static block to anchor joints to.
-}
anchor : Body
anchor =
    Physics.static
        [ ( Shape.block (Block3d.centeredOn Frame3d.atOrigin ( Length.meters 0.2, Length.meters 0.2, Length.meters 0.2 )), Material.wood )
        ]


unitBox : Body
unitBox =
    Physics.block
        (Block3d.centeredOn Frame3d.atOrigin
            ( Length.meters 1, Length.meters 1, Length.meters 1 )
        )
        Material.wood


{-| Thread contacts through `steps` simulation calls, waking all bodies each
step so sleeping can't freeze the scene mid-measurement.
-}
run : Int -> (Int -> Maybe (Int -> List Constraint)) -> List ( Int, Body ) -> List ( Int, Body )
run steps constrain bodies =
    loop steps constrain Physics.emptyContacts bodies


loop : Int -> (Int -> Maybe (Int -> List Constraint)) -> Physics.Contacts Int -> List ( Int, Body ) -> List ( Int, Body )
loop steps constrain contacts bodies =
    if steps <= 0 then
        bodies

    else
        let
            ( nextBodies, nextContacts ) =
                Physics.simulate { onEarth | contacts = contacts, constrain = constrain }
                    (List.map (Tuple.mapSecond Physics.wake) bodies)
        in
        loop (steps - 1) constrain nextContacts nextBodies


lookup : Int -> List ( Int, Body ) -> Maybe Body
lookup wanted bodies =
    bodies
        |> List.filter (\( id, _ ) -> id == wanted)
        |> List.head
        |> Maybe.map Tuple.second


{-| World-space distance between the two bodies' pivot points, in meters.
-}
pivotGap : Point3d Length.Meters Physics.BodyCoordinates -> Point3d Length.Meters Physics.BodyCoordinates -> Body -> Body -> Float
pivotGap pivot1 pivot2 body1 body2 =
    Length.inMeters
        (Point3d.distanceFrom
            (Point3d.placeIn (Physics.frame body1) pivot1)
            (Point3d.placeIn (Physics.frame body2) pivot2)
        )


speed : Body -> Float
speed body =
    Speed.inMetersPerSecond (Vector3d.length (Physics.velocity body))


constrainPair : List Constraint -> Int -> Maybe (Int -> List Constraint)
constrainPair constraints id1 =
    if id1 == 0 then
        Just
            (\id2 ->
                if id2 == 1 then
                    constraints

                else
                    []
            )

    else
        Nothing


{-| Run the same joint setup with two separately constructed 1 kg cubes, one
1 m per side and the other 10 m per side. The larger cube has 100 times the
rotational inertia. Both should have the same angular speed after one step.
-}
resistsSpin : String -> Constraint -> Test
resistsSpin name constraint =
    test name <|
        \_ ->
            let
                angularSpeed size =
                    let
                        side =
                            Length.meters size

                        cube =
                            Physics.block (Block3d.centeredOn Frame3d.atOrigin ( side, side, side )) Material.wood
                                |> Physics.scaleMassTo (Mass.kilograms 1)
                                |> Physics.setAngularVelocityTo (Vector3d.fromTuple AngularSpeed.radiansPerSecond ( 0, 0, 1 ))

                        ( bodies, _ ) =
                            Physics.simulate
                                { onEarth | gravity = Vector3d.zero, constrain = constrainPair [ constraint ] }
                                [ ( 0, Physics.static [] ), ( 1, cube ) ]
                    in
                    lookup 1 bodies |> Maybe.map (Physics.angularVelocity >> Vector3d.length >> AngularSpeed.inRadiansPerSecond)
            in
            case ( angularSpeed 1, angularSpeed 10 ) of
                ( Just small, Just large ) ->
                    Expect.all
                        [ \_ -> large |> Expect.within (Expect.Absolute 1.0e-8) small
                        , \_ -> large |> Expect.lessThan 0.1
                        ]
                        ()

                _ ->
                    Expect.fail "cube missing from simulation output"


type Joint
    = Hinge
    | Lock


jointName : Joint -> String
jointName joint =
    case joint of
        Hinge ->
            "hinge"

        Lock ->
            "lock"


{-| Two rotated rods have off-diagonal inverse inertia in world coordinates.
With aligned joint frames and coincident centers, one iteration should remove
almost all constrained relative spin. Swapping the bodies must do the same.
-}
coupledSpin : Joint -> Test
coupledSpin joint =
    test (jointName joint ++ " resolves coupled angular inertia in one iteration") <|
        \_ ->
            let
                rod =
                    Physics.block
                        (Block3d.centeredOn Frame3d.atOrigin ( Length.meters 4, Length.meters 0.2, Length.meters 0.4 ))
                        Material.wood

                a =
                    rod
                        |> Physics.scaleMassTo (Mass.kilograms 1)
                        |> Physics.rotateAround Axis3d.z (Angle.degrees 37)

                b =
                    rod
                        |> Physics.scaleMassTo (Mass.kilograms 3)
                        |> Physics.rotateAround Axis3d.y (Angle.degrees 51)
                        |> Physics.rotateAround Axis3d.z (Angle.degrees 23)
                        |> Physics.setAngularVelocityTo (Vector3d.fromTuple AngularSpeed.radiansPerSecond ( 1, -2, 0.5 ))

                check first second =
                    let
                        constraint =
                            case joint of
                                Lock ->
                                    Constraint.lock (Frame3d.relativeTo (Physics.frame first) Frame3d.atOrigin)
                                        (Frame3d.relativeTo (Physics.frame second) Frame3d.atOrigin)

                                Hinge ->
                                    Constraint.hinge (Axis3d.relativeTo (Physics.frame first) Axis3d.z)
                                        (Axis3d.relativeTo (Physics.frame second) Axis3d.z)

                        ( result, _ ) =
                            Physics.simulate
                                { onEarth | gravity = Vector3d.zero, collide = \_ _ -> False, solverIterations = 1, constrain = constrainPair [ constraint ] }
                                [ ( 0, first ), ( 1, second ) ]
                    in
                    case ( lookup 0 result, lookup 1 result ) of
                        ( Just firstBody, Just secondBody ) ->
                            let
                                ( x, y, z ) =
                                    Vector3d.minus (Physics.angularVelocity firstBody) (Physics.angularVelocity secondBody)
                                        |> Vector3d.toTuple AngularSpeed.inRadiansPerSecond
                            in
                            case joint of
                                Hinge ->
                                    sqrt (x * x + y * y) |> Expect.lessThan 0.05

                                Lock ->
                                    sqrt (x * x + y * y + z * z) |> Expect.lessThan 0.05

                        _ ->
                            Expect.fail "rods missing from simulation output"
            in
            Expect.all [ \_ -> check a b, \_ -> check b a ] ()


{-| A half turn can leave just one frame axis unchanged. Check all three for
a lock, and only the hinge line for a hinge (reversed directions are valid).
-}
recoversFromRotation : Joint -> Float -> Test
recoversFromRotation kind degrees =
    test (jointName kind ++ " recovers from " ++ String.fromFloat degrees ++ " degrees") <|
        \_ ->
            let
                ( joint, axis ) =
                    case kind of
                        Lock ->
                            ( Constraint.lock Frame3d.atOrigin Frame3d.atOrigin
                            , Axis3d.through Point3d.origin (Direction3d.xyZ (Angle.degrees 34) (Angle.degrees 27))
                            )

                        Hinge ->
                            ( Constraint.hinge Axis3d.z Axis3d.z, Axis3d.y )

                scene =
                    [ ( 0, Physics.static [] )
                    , ( 1, unitBox |> Physics.scaleMassTo (Mass.kilograms 1) |> Physics.rotateAround axis (Angle.degrees degrees) )
                    ]

                after steps =
                    run steps (constrainPair [ joint ]) scene |> lookup 1
            in
            case ( after 1, after 60 ) of
                ( Just first, Just settled ) ->
                    let
                        frame =
                            Physics.frame settled

                        alignment =
                            case kind of
                                Lock ->
                                    min (Direction3d.xComponent (Frame3d.xDirection frame))
                                        (min (Direction3d.yComponent (Frame3d.yDirection frame))
                                            (Direction3d.zComponent (Frame3d.zDirection frame))
                                        )

                                Hinge ->
                                    abs (Direction3d.zComponent (Frame3d.zDirection frame))
                    in
                    Expect.all
                        [ \_ -> Physics.angularVelocity first |> Vector3d.length |> AngularSpeed.inRadiansPerSecond |> Expect.atMost 80
                        , \_ -> alignment |> Expect.greaterThan 0.99999
                        ]
                        ()

                _ ->
                    Expect.fail "cube missing from simulation output"


suite : Test
suite =
    describe "constraints"
        [ resistsSpin "a lock resists spin equally at different cube sizes"
            (Constraint.lock Frame3d.atOrigin Frame3d.atOrigin)
        , resistsSpin "a hinge resists off-axis spin equally at different cube sizes"
            (Constraint.hinge Axis3d.x Axis3d.x)
        , coupledSpin Hinge
        , coupledSpin Lock
        , describe "hinge swing" (List.map (recoversFromRotation Hinge) [ 89.9, 90, 90.1, 135, 179.9 ])
        , describe "lock orientation" (List.map (recoversFromRotation Lock) [ 89.9, 90, 120, 179.9, 180, 180.1, 270 ])
        , test "reversed hinge axes allow free spin, including through a half turn" <|
            \_ ->
                let
                    joint =
                        Constraint.hinge Axis3d.z (Axis3d.reverse Axis3d.z)

                    cube =
                        unitBox
                            |> Physics.rotateAround Axis3d.z (Angle.degrees 180)
                            |> Physics.setAngularVelocityTo (Vector3d.fromTuple AngularSpeed.radiansPerSecond ( 0, 0, 4 ))

                    result =
                        run 120 (constrainPair [ joint ]) [ ( 0, Physics.static [] ), ( 1, cube ) ]
                in
                case lookup 1 result of
                    Just body ->
                        Physics.angularVelocity body |> Vector3d.zComponent |> AngularSpeed.inRadiansPerSecond |> Expect.within (Expect.Absolute 1.0e-8) 4

                    Nothing ->
                        Expect.fail "cube missing from simulation output"
        , test "pointToPoint: swinging pendulum keeps the pivots together" <|
            \_ ->
                let
                    -- box hanging 1 m below the anchor by its top-center point,
                    -- swung 30° to the side around the pivot so it keeps moving
                    pivotOnBox =
                        Point3d.meters 0 0 1

                    scene =
                        [ ( 0, anchor )
                        , ( 1
                          , unitBox
                                |> Physics.moveTo (Point3d.meters 0 0 -1)
                                |> Physics.rotateAround Axis3d.y (Angle.degrees 30)
                          )
                        ]

                    result =
                        run 300
                            (constrainPair [ Constraint.pointToPoint Point3d.origin pivotOnBox ])
                            scene
                in
                case ( lookup 0 result, lookup 1 result ) of
                    ( Just anchorBody, Just box ) ->
                        pivotGap Point3d.origin pivotOnBox anchorBody box
                            |> Expect.atMost 0.002

                    _ ->
                        Expect.fail "bodies are missing"
        , test "hinge: sideways-loaded door keeps its axis aligned and settles" <|
            \_ ->
                let
                    -- door hangs off the side of a vertical hinge, so gravity
                    -- loads the rotational rows with a constant torque
                    doorAxis =
                        Axis3d.through (Point3d.meters 1 0 0) Direction3d.z

                    scene =
                        [ ( 0, anchor )
                        , ( 1
                          , Physics.block
                                (Block3d.centeredOn Frame3d.atOrigin
                                    ( Length.meters 1, Length.meters 0.2, Length.meters 0.2 )
                                )
                                Material.wood
                                |> Physics.moveTo (Point3d.meters -1 0 0)
                          )
                        ]

                    result =
                        run 300
                            (constrainPair [ Constraint.hinge Axis3d.z doorAxis ])
                            scene
                in
                case ( lookup 0 result, lookup 1 result ) of
                    ( Just anchorBody, Just door ) ->
                        let
                            axisError =
                                1 - Direction3d.zComponent (Direction3d.placeIn (Physics.frame door) Direction3d.z)
                        in
                        Expect.all
                            [ \_ -> axisError |> Expect.atMost 0.00001
                            , \_ -> pivotGap Point3d.origin (Point3d.meters 1 0 0) anchorBody door |> Expect.atMost 0.002
                            , \_ -> speed door |> Expect.atMost 0.000001
                            ]
                            ()

                    _ ->
                        Expect.fail "bodies are missing"
        , test "pointToPoint: swinging 5-box chain stays taut" <|
            \_ ->
                let
                    -- boxes chained face-to-face off the anchor, started
                    -- horizontally so the chain whips down before settling
                    chainLink id1 =
                        Just
                            (\id2 ->
                                if id2 - id1 == 1 then
                                    [ Constraint.pointToPoint
                                        (Point3d.meters 0.5 0 0)
                                        (Point3d.meters -0.5 0 0)
                                    ]

                                else
                                    []
                            )

                    scene =
                        ( 0, anchor )
                            :: List.map
                                (\i -> ( i, unitBox |> Physics.moveTo (Point3d.meters (toFloat i) 0 0) ))
                                (List.range 1 5)

                    result =
                        run 600 chainLink scene

                    gaps =
                        List.map2
                            (\( _, upper ) ( _, lower ) ->
                                pivotGap (Point3d.meters 0.5 0 0) (Point3d.meters -0.5 0 0) upper lower
                            )
                            result
                            (List.drop 1 result)

                    speeds =
                        List.map (\( _, body ) -> speed body) result
                in
                Expect.all
                    [ \_ -> List.maximum gaps |> Maybe.withDefault (1 / 0) |> Expect.atMost 0.005
                    , -- an energy bound: the chain may still swing, but must not blow up
                      \_ -> List.maximum speeds |> Maybe.withDefault (1 / 0) |> Expect.atMost 10
                    ]
                    ()
        , test "lock: cantilevered box stays rigidly attached and settles" <|
            \_ ->
                let
                    -- box locked 1 m off the side of the anchor: gravity loads
                    -- both the translational and the rotational rows
                    frameOnBox =
                        Frame3d.atPoint (Point3d.meters 1 0 0)

                    scene =
                        [ ( 0, anchor )
                        , ( 1, unitBox |> Physics.moveTo (Point3d.meters -1 0 0) )
                        ]

                    result =
                        run 300
                            (constrainPair [ Constraint.lock Frame3d.atOrigin frameOnBox ])
                            scene
                in
                case ( lookup 0 result, lookup 1 result ) of
                    ( Just anchorBody, Just box ) ->
                        let
                            axisError =
                                1 - Direction3d.zComponent (Direction3d.placeIn (Physics.frame box) Direction3d.z)
                        in
                        Expect.all
                            [ \_ -> axisError |> Expect.atMost 0.00001
                            , \_ -> pivotGap Point3d.origin (Point3d.meters 1 0 0) anchorBody box |> Expect.atMost 0.001
                            , \_ -> speed box |> Expect.atMost 0.000001
                            ]
                            ()

                    _ ->
                        Expect.fail "bodies are missing"
        ]
