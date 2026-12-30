# Basketball Play Analysis

A research project for analyzing animated basketball plays with object detection, multi-object tracking, basketball event interpretation, play-story generation, and retrieval-based comparison.

## Project status and scope

This repository is a cleaned, organized baseline of the uploaded project. The existing implementation is notebook-led: the notebooks contain the current detection, tracking, event interpretation, and RAG workflows. It is **not yet** a production-ready installable backend or command-line application. The accompanying assessment task asks a future implementation to turn these workflows into a reliable backend while preserving the existing data contracts.

## Repository layout

```text
.
├── assessment/                 # Long-horizon task prompt and verifier design
├── artifacts/
│   ├── benchmarks/             # Existing benchmark results
│   ├── cache/                  # Existing embedding and LLM caches
│   └── tracking/               # Existing tracking CSV; generated video output goes here
├── data/
│   ├── court/                  # Court background image
│   ├── frames/                 # Extracted image frames
│   ├── stories/library/        # Reference offense stories
│   ├── stories/queries/        # Similar-play query stories
│   └── videos/{test,training}/ # Original test and training videos
├── docs/                       # Research notes and original presentation
├── models/                     # Fine-tuned YOLO weights
└── notebooks/                  # Cleaned notebooks; code retained, stale outputs removed
```

## Requirements

The original notebooks use Python and the following main packages:

```bash
python -m pip install ultralytics opencv-python matplotlib pillow pandas numpy tqdm openai jupyter
```

Some notebook cells use optional packages depending on the selected workflow. Install any additional package reported as missing by the notebook. The RAG/LLM comparison notebook requires an OpenAI API key supplied through the `OPENAI_API_KEY` environment variable. Do not commit API keys or other secrets.

## Running the existing workflow

Run notebooks from the repository root so the relative paths resolve:

1. `notebooks/00_video_frame_extraction.ipynb` extracts frames from `data/videos/training/` into `data/frames/`.
2. `notebooks/01_detection_and_tracking.ipynb` loads `models/weights.pt` and `data/videos/test/test_14.mp4`, then writes the annotated video and tracking CSV under `artifacts/tracking/`.
3. `notebooks/02_basketball_event_analysis.ipynb` reads the tracking CSV and writes play stories under `data/stories/library/`.
4. `notebooks/03_rag_and_llm_comparison.ipynb` compares generated/query stories and writes benchmark output under `artifacts/benchmarks/`.

Notebook outputs were cleared to make the notebooks easier to review and reduce stale embedded output. The original code cells and markdown cells were retained. Run each notebook in order when reproducing results.

## Existing data contracts

The tracking CSV currently uses these columns: `frame`, `time_seconds`, `class`, `track_id`, `x`, `y`, and `confidence`. The story workflow uses plain-text files in the reference library and query directories. Preserve these interfaces when extending the project unless a backwards-compatible migration is provided.

## Existing benchmark

`artifacts/benchmarks/results_detail.csv` contains the recorded comparison results from the original project. The previously reported 19/20 top-three result is an existing recorded result, not a benchmark independently reproduced as part of this cleanup.

## Important limitations

- The notebooks were reorganized and their relative paths updated, but the underlying algorithms have not been rewritten or independently validated in this cleanup.
- The model weights are preserved as supplied; the training provenance and exact class mapping should be documented before production use.
- Video inference may require compatible PyTorch/Ultralytics versions and suitable CPU/GPU resources.
- Cache files are retained as historical artifacts. A future backend should validate cache keys against all relevant input/model/configuration versions.
- The `data/videos/test/` and `data/videos/training/` directories retain the supplied source collections. Some clips may be duplicated across collections intentionally; no source media was deleted.

## License

MIT. See [`LICENSE`](LICENSE).
