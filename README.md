## Units and coordinates

- Positions are in centimetres.
- Axes follow the Unreal engine convention: X forward, Y right, Z up
  (left-handed).
- Rotations are quaternions in (x, y, z, w) order.
- The `pos_*` columns in joints.csv are raw joint positions in the
  headset's tracking space, exactly as recorded.
- The `world_*` columns are the same positions transformed into world
  space with the frame's TrackingToWorld (world = R * pos + t), so they
  line up with the head and hand positions in frames.csv.
- Head, left hand, right hand and TrackingToWorld (columns `head_*`,
  `left_hand_*`, `right_hand_*`, `t2w_*` in frames.csv) are recorded in
  world space directly. Hand columns are NA in samples where the hand
  was not tracked.

