# fishtrack23

Copy of 13 sequences of FishTrack23, used in J1 bloc 2 to check a folder tree
and its metadata table (`fishtrack23_metadata.csv`).

- The VIAME CSVs are copied unchanged. The videos are empty files (0 bytes)
  with their original name.
- The metadata table is written for the training: `vessel` and `station` are
  read in the folder names, `source` comes from the paper. It has three holes
  on purpose (see `data-raw/fishtrack23.R`).

FishTrack23 is distributed under the CC BY 4.0 licence. Cite:

Dawkins, M., Prior, J., Lewis, B., Faillettaz, R., Banez, T., Salvi, M.,
Rollo, A., Simon, J., Campbell, M., Lucero, M., Chaudhary, A., Richards, B., &
Hoogs, A. (2024). FishTrack23: An Ensemble Underwater Dataset for
Multi-Object Tracking. *Proceedings of the IEEE/CVF Winter Conference on
Applications of Computer Vision (WACV)*, 7167-7176.
<https://doi.org/10.1109/WACV57701.2024.00701>
