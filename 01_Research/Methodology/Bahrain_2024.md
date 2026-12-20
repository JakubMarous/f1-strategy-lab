# Bahrain 2024 pilot
## What happened on track

All 20 drivers started on soft tyres. The two Red Bulls switched to hard and returned to soft for the finish. Third-placed Carlos Sainz ran two consecutive hard stints after his first stop. Max Verstappen stopped at the end of laps 17 and 37. These observations describe the strategies actually run.

## Construction and checks

Each row identifies one completed lap by session, car number and driver lap number. The official classification supplies finishing order and distance. Ten drivers completed 57 laps, nine completed 56 and one completed 55. The pipeline checks the exact set of lap keys for each driver, including uniqueness. It joins tyres using inclusive stint boundaries. All 1,129 rows have one matching stint and a recorded lap duration in seconds. Tyre age at the end of a lap includes use before the current stint.

All 43 pit records match an in-lap and the following out-lap. Pit-lane seconds include traversal of the lane. Stationary service time is missing throughout this race. Estimating the net time cost of a stop requires a normal-running reference.

## Pace sample

The model uses 988 laps, including 719 hard and 269 soft laps. The first lap, in-laps, out-laps and deleted times are excluded. For sector yellows, any driver lap overlapping the interval from the yellow signal to the next clear signal for that sector is excluded, even if the driver was elsewhere on track. The race had three such intervals. There were 42 flagged lap overlaps and 20 deleted times. Flag counts can overlap. Race-control deletion notices are matched by driver and lap time to the millisecond, including messages referring to the next lap. All matches are unique.

## Model and validation

The baseline explains lap time using a driver intercept, tyre compound and a linear race-lap trend. The extended model adds a separate linear tyre-age slope per compound. The race-lap term approximates race-wide changes such as falling fuel load and track evolution. Predictions for a driver can use information from their other stints in the same race.

At the same race lap and for the same driver, one extra lap on the tyres is associated with an estimated 0.111 seconds on hard and 0.128 seconds on soft. Compound choice and stint timing reflect teams' decisions. Traffic, fuel mass, deliberate pace management and track evolution are only partly observed. The slopes measure an association within this race. Their difference alone does not establish a reliable compound ranking.

Each validation fold holds out one whole eligible stint and refits both models. Across the 62 stints with eligible laps, mean absolute error falls from 0.633 to 0.350 seconds per lap, weighting each lap equally. Hülkenberg's one-lap opening stint contributes no eligible laps. The test measures reconstruction of pace within Bahrain 2024. Future-race performance, cumulative strategy time and the cost of changing pit windows still need separate validation.
