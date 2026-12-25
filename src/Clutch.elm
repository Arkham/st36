module Clutch exposing (lift, pulled, slips, teeth, wolfTeeth)

-- Turned backwards, the click holds the winding pinion still. The ramps push
-- the clutch along the stem and the yoke spring snaps it into the next gap.

import Array


teeth =
    10



-- The other face drives the setting wheel.


wolfTeeth =
    11


samples =
    Array.fromList
        [ 0, 0, 0.0055, 0.0115, 0.0168, 0.0221, 0.0274, 0.0334, 0.0387, 0.044, 0.05, 0.0553, 0.0606, 0.0659, 0.0719, 0.0772, 0.0825, 0.0878, 0.0938, 0.0991, 0.1044, 0.1098, 0.1151, 0.121, 0.1264, 0.1317, 0.137, 0.1423, 0.1476, 0.1536, 0.1589, 0.1642, 0.1695, 0.1748, 0.1801, 0.1855, 0.1908, 0.1961, 0.2014, 0.2067, 0.212, 0.2173, 0.2226, 0.228, 0.2333, 0.2386, 0.2439, 0.2485, 0.2531 ]


phase lag =
    lag - toFloat (floor lag)



-- Travel along the stem, in millimetres, for a lag measured in teeth.


lift lag =
    along samples (phase lag)



-- Travel as the crown pulls out. The setting lever swings freely until it meets
-- the yoke, then pushes it over.


pulled slide =
    along contact slide


contact =
    Array.fromList
        [ 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.005, 0.0621, 0.1191, 0.1779, 0.2382, 0.2986, 0.359, 0.416, 0.4629, 0.5048, 0.5366, 0.5584, 0.5785, 0.5969, 0.6119, 0.627, 0.6404, 0.6521, 0.6638, 0.6738, 0.6822, 0.6906, 0.6989, 0.7056, 0.7123, 0.7173 ]


along table t =
    let
        last =
            Array.length table - 1

        x =
            toFloat last * clamp 0 1 t

        i =
            min (last - 1) (floor x)

        at n =
            Maybe.withDefault 0 (Array.get n table)
    in
    at i + (at (i + 1) - at i) * (x - toFloat i)


slips lag =
    floor (lag + 1.0e-9)
