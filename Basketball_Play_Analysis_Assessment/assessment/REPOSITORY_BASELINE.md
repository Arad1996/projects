# Repository baseline and scope

## Starting point

The assessment baseline is the cleaned project in this archive. The source project was supplied as a ZIP and did not include Git metadata or a public repository URL. Therefore no source commit hash can truthfully be cited for the user's project. Before submitting to an assessment that strictly requires a public Git repository pinned to a commit, publish this cleaned baseline to a repository you control, retain the MIT license, and cite the resulting immutable commit SHA.

## Main areas touched by the task

- `notebooks/01_detection_and_tracking.ipynb`: existing YOLO/BoT-SORT detection and tracking workflow.
- `notebooks/02_basketball_event_analysis.ipynb`: possession, court zones, screens, event interpretation, and story generation.
- `notebooks/03_rag_and_llm_comparison.ipynb`: downstream story retrieval and comparison compatibility.
- `notebooks/00_video_frame_extraction.ipynb`: video frame extraction.
- `models/weights.pt`: supplied fine-tuned model.
- `artifacts/tracking/player_positions.csv`: existing tracking output and schema reference.
- `data/stories/`: reference and query story corpora.

## Baseline limitations

The uploaded ZIP contained no Git history, automated test suite, or separately packaged Python backend. The notebooks have been preserved as the source of truth for existing behaviour; their saved outputs were cleared and their relative paths updated for this layout. No claim is made that the proposed backend task has already been implemented.
