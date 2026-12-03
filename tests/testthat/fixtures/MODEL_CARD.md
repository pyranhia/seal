---
library_name: viame
pipeline_tag: object-detection
tags:
- viame
- ocv_windowed
- rf_detr
---

# Trained VIAME model

Trained with `viame train` on 2026-01-01.

## Model details

| | |
|---|---|
| Detector | ocv_windowed (rf_detr) |
| Detector pipeline | `detector.pipe` |
| Training config | `train_detector_rf_detr_n_384.conf` |
| Seed weights | none (trained from the configuration's defaults) |
| Frames used | all frames |

## Categories

The model was trained over 2 categories, as declared by the labels file.

| Category | Also matched as | Train annotations | Validation annotations |
|---|---|---:|---:|
| merlu |  | 10 | 4 |
| sardine |  | 3 | 1 |
| **Total** | | 13 | 5 |

## Data splits

| Split | Sequences | Frames | Annotated frames | Annotations |
|---|---:|---:|---:|---:|
| Train | 1 | 12 | 10 | 13 |
| Validation | 1 | 5 | 4 | 5 |
| Test | 1 | | | |

The exact frame lists are in `splits/train_frames.txt` and `splits/validation_frames.txt`.

### Train

- `/home/fake_user/data/B01_S01` (12 frames)

### Validation

- `C:\Users\fake_user\data\B01_S02` (5 frames)

### Test

- `/home/fake_user/data/B02_S01`

## Evaluation

A test set was given but could not be scored; see the training log.
