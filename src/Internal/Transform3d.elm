module Internal.Transform3d exposing
    ( Orientation3d
    , Transform3d
    , atOrigin
    , atPoint
    , derotate
    , directionPlaceIn
    , directionRelativeTo
    , fromOriginAndBasis
    , identity
    , inertiaPlaceIn
    , inertiaRotateIn
    , inverse
    , invertedInertiaRotateIn
    , lerp
    , moveTo
    , normalize
    , orientation
    , orientationPlaceIn
    , originPoint
    , placeIn
    , pointPlaceIn
    , pointRelativeTo
    , relativeOrientation
    , relativeTo
    , rotate
    , rotateAroundOwn
    , rotateBy
    , rotationError
    , translateBy
    )

import Internal.Matrix3 as Mat3 exposing (Mat3)
import Internal.Vector3 as Vec3 exposing (Vec3)


type Transform3d coordinates defines
    = Transform3d Vec3 Orientation3d


fromOriginAndBasis : Vec3 -> Vec3 -> Vec3 -> Vec3 -> Transform3d coordinates defines
fromOriginAndBasis origin x y z =
    let
        m00 =
            x.x

        m10 =
            x.y

        m20 =
            x.z

        m01 =
            y.x

        m11 =
            y.y

        m21 =
            y.z

        m02 =
            z.x

        m12 =
            z.y

        m22 =
            z.z

        tr =
            m00 + m11 + m22
    in
    if tr > 0 then
        let
            s =
                -- s=4*qw
                sqrt (tr + 1.0) * 2
        in
        Transform3d origin
            (Orientation3d
                ((m21 - m12) / s)
                ((m02 - m20) / s)
                ((m10 - m01) / s)
                (0.25 * s)
            )

    else if (m00 - m11 > 0) && (m00 - m22 > 0) then
        let
            s =
                -- s=4*qx
                sqrt (1.0 + m00 - m11 - m22) * 2
        in
        Transform3d origin
            (Orientation3d
                (0.25 * s)
                ((m01 + m10) / s)
                ((m02 + m20) / s)
                ((m21 - m12) / s)
            )

    else if m11 - m22 > 0 then
        let
            s =
                -- s=4*qy
                sqrt (1.0 + m11 - m00 - m22) * 2
        in
        Transform3d origin
            (Orientation3d
                ((m01 + m10) / s)
                (0.25 * s)
                ((m12 + m21) / s)
                ((m02 - m20) / s)
            )

    else
        let
            s =
                -- s=4*qz
                sqrt (1.0 + m22 - m00 - m11) * 2
        in
        Transform3d origin
            (Orientation3d
                ((m02 + m20) / s)
                ((m12 + m21) / s)
                (0.25 * s)
                ((m10 - m01) / s)
            )


atOrigin : Transform3d coordinates defines
atOrigin =
    Transform3d Vec3.zero identity


atPoint : Vec3 -> Transform3d coordinates defines
atPoint point =
    Transform3d point identity


pointPlaceIn : Transform3d coordinates defines -> Vec3 -> Vec3
pointPlaceIn (Transform3d globalOrigin (Orientation3d qx qy qz qw)) { x, y, z } =
    let
        ix =
            qw * x + qy * z - qz * y

        iy =
            qw * y + qz * x - qx * z

        iz =
            qw * z + qx * y - qy * x

        iw =
            -qx * x - qy * y - qz * z
    in
    -- Vec3.add globalOrigin (rotate globalOrientation localPoint)
    { x = ix * qw + iw * -qx + iy * -qz - iz * -qy + globalOrigin.x
    , y = iy * qw + iw * -qy + iz * -qx - ix * -qz + globalOrigin.y
    , z = iz * qw + iw * -qz + ix * -qy - iy * -qx + globalOrigin.z
    }


inertiaPlaceIn : Transform3d coordinates defines -> Vec3 -> Float -> Mat3 -> Mat3
inertiaPlaceIn ((Transform3d { x, y, z } _) as transform3d) centerOfMass mass inertia =
    let
        -- rotate inertia into the frame
        rotatedInertia =
            inertiaRotateIn transform3d inertia

        -- calculate the translation of inertia
        inertiaOffset =
            Mat3.pointInertia mass (x - centerOfMass.x) (y - centerOfMass.y) (z - centerOfMass.z)
    in
    Mat3.add rotatedInertia inertiaOffset


inertiaRotateIn : Transform3d coordinates defines -> Mat3 -> Mat3
inertiaRotateIn transform3d inertia =
    let
        rotation =
            orientation transform3d
    in
    Mat3.mul
        rotation
        (Mat3.mul inertia (Mat3.transpose rotation))


invertedInertiaRotateIn : Transform3d coordinates defines -> Vec3 -> Mat3
invertedInertiaRotateIn transform3d invInertia =
    let
        { m11, m21, m31, m12, m22, m32, m13, m23, m33 } =
            orientation transform3d

        a =
            invInertia.x

        b =
            invInertia.y

        c =
            invInertia.z
    in
    { m11 = m11 * m11 * a + m12 * m12 * b + m13 * m13 * c
    , m21 = m21 * m11 * a + m22 * m12 * b + m23 * m13 * c
    , m31 = m31 * m11 * a + m32 * m12 * b + m33 * m13 * c
    , m12 = m11 * m21 * a + m12 * m22 * b + m13 * m23 * c
    , m22 = m21 * m21 * a + m22 * m22 * b + m23 * m23 * c
    , m32 = m31 * m21 * a + m32 * m22 * b + m33 * m23 * c
    , m13 = m11 * m31 * a + m12 * m32 * b + m13 * m33 * c
    , m23 = m21 * m31 * a + m22 * m32 * b + m23 * m33 * c
    , m33 = m31 * m31 * a + m32 * m32 * b + m33 * m33 * c
    }


pointRelativeTo : Transform3d coordinates defines -> Vec3 -> Vec3
pointRelativeTo (Transform3d localOrigin localOrientation) worldPoint =
    derotate localOrientation (Vec3.sub worldPoint localOrigin)


directionRelativeTo : Transform3d coordinates defines -> Vec3 -> Vec3
directionRelativeTo (Transform3d _ localOrientation) worldVector =
    derotate localOrientation worldVector


directionPlaceIn : Transform3d coordinates defines -> Vec3 -> Vec3
directionPlaceIn (Transform3d _ globalOrientation) worldVector =
    rotate globalOrientation worldVector


placeIn :
    Transform3d globalCoordinates { defines : localCoordinates }
    -> Transform3d localCoordinates defines
    -> Transform3d globalCoordinates defines
placeIn (Transform3d globalPosition globalOrientation) (Transform3d localPosition localOrientation) =
    Transform3d
        (Vec3.add globalPosition (rotate globalOrientation localPosition))
        (mul globalOrientation localOrientation)


relativeTo :
    Transform3d globalCoordinates { defines : localCoordinates }
    -> Transform3d globalCoordinates defines
    -> Transform3d localCoordinates defines
relativeTo ((Transform3d _ (Orientation3d x y z w)) as t1) (Transform3d p2 o2) =
    Transform3d
        (pointRelativeTo t1 p2)
        -- Assuming normalized quaternion, we can conjugate it to inverse
        (mul (Orientation3d -x -y -z w) o2)


{-| The same as `Transform.relativeTo Transform.atOrigin`
-}
inverse :
    Transform3d globalCoordinates { defines : localCoordinates }
    -> Transform3d localCoordinates { defines : globalCoordinates }
inverse ((Transform3d _ (Orientation3d x y z w)) as transform3d) =
    Transform3d
        (pointRelativeTo transform3d Vec3.zero)
        -- Assuming normalized quaternion, we can conjugate it to inverse
        (Orientation3d -x -y -z w)


normalize : Transform3d coordinates defines -> Transform3d coordinates defines
normalize (Transform3d localOrigin (Orientation3d x y z w)) =
    let
        len =
            sqrt (x * x + y * y + z * z + w * w)
    in
    Transform3d localOrigin (Orientation3d (x / len) (y / len) (z / len) (w / len))


{-| Interpolate between two transforms. Origin is linearly interpolated;
orientation uses nlerp (normalized linear interpolation), which is accurate
for the small rotations between consecutive simulation steps and avoids
the trig in slerp. Handles quaternion double-cover by negating one of the
quaternions if their dot product is negative, so we always rotate the
short way around.
-}
lerp : Float -> Transform3d coordinates defines -> Transform3d coordinates defines -> Transform3d coordinates defines
lerp t (Transform3d o1 (Orientation3d x1 y1 z1 w1)) (Transform3d o2 (Orientation3d x2 y2 z2 w2)) =
    let
        dot =
            x1 * x2 + y1 * y2 + z1 * z2 + w1 * w2

        x2c =
            if dot < 0 then
                -x2

            else
                x2

        y2c =
            if dot < 0 then
                -y2

            else
                y2

        z2c =
            if dot < 0 then
                -z2

            else
                z2

        w2c =
            if dot < 0 then
                -w2

            else
                w2

        x =
            x1 + (x2c - x1) * t

        y =
            y1 + (y2c - y1) * t

        z =
            z1 + (z2c - z1) * t

        w =
            w1 + (w2c - w1) * t

        len =
            sqrt (x * x + y * y + z * z + w * w)
    in
    Transform3d
        { x = o1.x + (o2.x - o1.x) * t
        , y = o1.y + (o2.y - o1.y) * t
        , z = o1.z + (o2.z - o1.z) * t
        }
        (Orientation3d (x / len) (y / len) (z / len) (w / len))


originPoint : Transform3d coordinates defines -> Vec3
originPoint (Transform3d localOrigin _) =
    localOrigin


{-| Accumulate a placement onto a stored orientation; shares the transform's
quaternion by reference when the stored one is identity.
-}
orientationPlaceIn : Transform3d coordinates defines -> Orientation3d -> Orientation3d
orientationPlaceIn (Transform3d _ globalOrientation) localOrientation =
    if localOrientation == identity then
        globalOrientation

    else
        mul globalOrientation localOrientation


{-| The rotation taking a direction from `b`'s frame to `a`'s: `a* ⊗ b`.
`rotate` crosses `b`-body → `a`-body; `derotate` reverses.
-}
relativeOrientation : Orientation3d -> Orientation3d -> Orientation3d
relativeOrientation (Orientation3d ax ay az aw) (Orientation3d bx by bz bw) =
    -- `mul` with the first quaternion conjugated inline (`q1x/y/z`)
    let
        q1x =
            -ax

        q1y =
            -ay

        q1z =
            -az
    in
    Orientation3d
        (q1x * bw + q1y * bz - q1z * by + aw * bx)
        (-q1x * bz + q1y * bw + q1z * bx + aw * by)
        (q1x * by - q1y * bx + q1z * bw + aw * bz)
        (-q1x * bx - q1y * by - q1z * bz + aw * bw)


{-| Angular error from the first frame to the second in their shared coordinates.
Twice the vector part of the shortest relative quaternion is axis × 2 sin(angle/2).
It agrees with the rotation vector near zero and stays finite at a half turn.
-}
rotationError : Transform3d coordinates a -> Transform3d coordinates b -> Vec3
rotationError (Transform3d _ (Orientation3d ax ay az aw)) (Transform3d _ b) =
    let
        (Orientation3d x y z w) =
            mul b (Orientation3d -ax -ay -az aw)

        scale =
            if w < 0 then
                -2

            else
                2
    in
    { x = scale * x, y = scale * y, z = scale * z }


orientation : Transform3d coordinates defines -> Mat3
orientation (Transform3d _ (Orientation3d x y z w)) =
    { m11 = 1 - 2 * y * y - 2 * z * z
    , m12 = 2 * x * y - 2 * w * z
    , m13 = 2 * x * z + 2 * w * y
    , m21 = 2 * x * y + 2 * w * z
    , m22 = 1 - 2 * x * x - 2 * z * z
    , m23 = 2 * y * z - 2 * w * x
    , m31 = 2 * x * z - 2 * w * y
    , m32 = 2 * y * z + 2 * w * x
    , m33 = 1 - 2 * x * x - 2 * y * y
    }


moveTo :
    Vec3
    -> Transform3d coordinates defines1
    -> Transform3d coordinates defines2
moveTo newOrigin (Transform3d _ localOrientation) =
    Transform3d newOrigin localOrientation


translateBy : Vec3 -> Transform3d coordinates defines1 -> Transform3d coordinates defines2
translateBy vector (Transform3d localOrigin localOrientation) =
    Transform3d (Vec3.add vector localOrigin) localOrientation


rotateAroundOwn : Vec3 -> Float -> Transform3d coordinates defines1 -> Transform3d coordinates defines2
rotateAroundOwn axis angle (Transform3d localOrigin localOrientation) =
    Transform3d localOrigin (mul (fromAngleAxis angle axis) localOrientation)


{-| angularDistance = angularVelocity x dt
-}
rotateBy : Vec3 -> Transform3d coordinates defines1 -> Transform3d coordinates defines2
rotateBy { x, y, z } (Transform3d localOrigin (Orientation3d qx qy qz qw)) =
    Transform3d localOrigin
        (Orientation3d
            (qx + (x * qw + y * qz - z * qy) * 0.5)
            (qy + (y * qw + z * qx - x * qz) * 0.5)
            (qz + (z * qw + x * qy - y * qx) * 0.5)
            (qw + (-x * qx - y * qy - z * qz) * 0.5)
        )


type Orientation3d
    = Orientation3d Float Float Float Float


identity : Orientation3d
identity =
    Orientation3d 0 0 0 1


fromAngleAxis : Float -> Vec3 -> Orientation3d
fromAngleAxis angle axis =
    let
        { x, y, z } =
            Vec3.normalize axis

        theta =
            angle * 0.5

        c =
            cos theta

        s =
            sin theta
    in
    Orientation3d (x * s) (y * s) (z * s) c


mul : Orientation3d -> Orientation3d -> Orientation3d
mul (Orientation3d q1x q1y q1z q1w) (Orientation3d q2x q2y q2z q2w) =
    Orientation3d
        (q1x * q2w + q1y * q2z - q1z * q2y + q1w * q2x)
        (-q1x * q2z + q1y * q2w + q1z * q2x + q1w * q2y)
        (q1x * q2y - q1y * q2x + q1z * q2w + q1w * q2z)
        (-q1x * q2x - q1y * q2y - q1z * q2z + q1w * q2w)


rotate : Orientation3d -> Vec3 -> Vec3
rotate (Orientation3d qx qy qz qw) { x, y, z } =
    -- faster quaternion rotation
    -- https://www.johndcook.com/blog/2021/06/16/faster-quaternion-rotations/
    let
        ix =
            2 * (qy * z - qz * y)

        iy =
            2 * (qz * x - qx * z)

        iz =
            2 * (qx * y - qy * x)
    in
    { x = x + qw * ix + qy * iz - qz * iy
    , y = y + qw * iy + qz * ix - qx * iz
    , z = z + qw * iz + qx * iy - qy * ix
    }


derotate : Orientation3d -> Vec3 -> Vec3
derotate (Orientation3d qx qy qz qw) { x, y, z } =
    let
        ix =
            -qw * x + qy * z - qz * y

        iy =
            -qw * y + qz * x - qx * z

        iz =
            -qw * z + qx * y - qy * x

        iw =
            -qx * x - qy * y - qz * z
    in
    { x = ix * -qw + iw * -qx + iy * -qz - iz * -qy
    , y = iy * -qw + iw * -qy + iz * -qx - ix * -qz
    , z = iz * -qw + iw * -qz + ix * -qy - iy * -qx
    }
