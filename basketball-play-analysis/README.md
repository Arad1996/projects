# Basketball Play Analysis

I built this project to answer a question I’ve come across as a player and coach. If two teams run the same play under different names, can we recognize it from how the players move and where the ball goes?

The notebooks track players, the ball and screen markers in animated basketball diagrams. They turn those movements into a written play description, then compare it with a library of offensive plays.

## Follow a play

Open [Screen the Screener](data/stories/library/BASELINE%20VS%20MAN%20BOX%2C%20SCREEN%20THE%20SCREENER.txt) to see an example. The ball starts with player 3 on the right block. Player 4 moves to the right short corner. Each step records player positions, possession and screens so you can follow the sequence without replaying the video.

The repository includes [tracking data](artifacts/tracking/player_positions.csv), [20 reference plays](data/stories/library), [20 query descriptions](data/stories/queries) and [recorded model comparisons](artifacts/benchmarks/results_detail.csv). You can explore these files without running the models.

## Run the notebooks

From the project root, create a Python environment and start Jupyter.

```bash
python -m venv .venv
source .venv/bin/activate
python -m pip install -r requirements.txt
python -m jupyter lab
```

On Windows PowerShell, activate the environment with `.venv\Scripts\Activate.ps1`. The notebooks use paths relative to the repository root. If the kernel starts in `notebooks/`, run `%cd ..` once in that kernel before running the cells.

| Notebook | What it does |
| --- | --- |
| [00 · Frame extraction](notebooks/00_video_frame_extraction.ipynb) | Samples training videos into `data/frames/`. Skip this step to use the included frames. |
| [01 · Detection and tracking](notebooks/01_detection_and_tracking.ipynb) | Loads `models/weights.pt` and [test_14.mp4](data/videos/test/test_14.mp4). Writes an annotated video and player positions to `artifacts/tracking/`. |
| [02 · Event analysis](notebooks/02_basketball_event_analysis.ipynb) | Reads the tracking CSV, identifies possession changes and screens, and writes a text story to `data/stories/library/`. |
| [03 · Play matching](notebooks/03_rag_and_llm_comparison.ipynb) | Retrieves candidate plays and compares model rankings against the expected match for each query. Writes results to `artifacts/benchmarks/`. |

For a first run, start at 02 with the included CSV or at 03 with the existing stories. Rerunning notebooks can replace files with matching names.

In 02, set `PLAY_NAME` manually or install EasyOCR for automatic title recognition. In 03, set `OPENAI_API_KEY` in your environment or enter it at the prompt. Check the model names available to your account before running. New API calls may incur charges.

## Data formats

The tracking CSV has one row per tracked object per frame. It records `frame`, `time_seconds`, `class`, `track_id`, `x`, `y` and `confidence`.

Stories are plain text. Query filenames identify the expected reference plays for the comparison. Some clips appear in both video folders, so use a separate set of games for independent evaluation.

[Project presentation](docs/Basketball_Play_Analysis.ppt) · [Data sources](docs/RESEARCH_NOTES.md) · [MIT license for project code](LICENSE)

Third-party media and model assets retain their respective terms.
