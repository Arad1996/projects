# Basketball_Play_Analysis

Teaching a computer to watch an animated basketball play, turn it into a written story, and find the most similar past play.

## How it works

1. **Video**: an animated play diagram goes in.
2. **Detection**: a fine-tuned YOLO model finds the ball, players 1–5 and screens.
3. **Tracking**: positions are saved to a CSV file.
4. **Play story**: simple distance rules find passes, dribbles, screens and shots.
5. **Matching**: RAG + LLM find the most similar offense story.

## Files

| File | What it does |
|---|---|
| `frame_video_1.ipynb` | Cuts videos into pictures (every 0.5 s) for Roboflow |
| `weights.pt` | Fine-tuned YOLO model |
| `detection_process.ipynb` | Tracks objects, saves `player_positions.csv` and a tracked video |
| `ball_players_screens.ipynb` | Writes the play story to `offense_stories/` |
| `offense_model_comparison.ipynb` | Compares LLMs at finding similar plays |
| `results_detail.csv` | Test results |

## Setup

```bash
pip install ultralytics opencv-python matplotlib pillow pandas numpy tqdm openai easyocr jupyter
```

The last notebook needs an OpenAI API key in `OPENAI_API_KEY`. Never write the key in the code.

## Run

1. Put `weights.pt`, the video (`test_14.mp4`) and `background.jpeg` in the project folder.
2. Run `detection_process.ipynb`.
3. Run `ball_players_screens.ipynb`.
4. Add the test stories to `similar_offense_stories/` (each file name is the correct answer).
5. Run `offense_model_comparison.ipynb`.

## Results

20 offense stories in the library and 20 similar (not identical) test stories. The search step put the correct play in the top 3 for 19 of 20 tests.

| Model | Correct |
|---|---|
| gpt-6-luna | 95% |
| gpt-5.4-nano | 50% |
| gpt-4o-mini | 30% |

"Correct" means the right play was picked with a score of 80 or more.

## Next steps

- Test more LLMs.
- Add more offense stories and harder tests.
- Extend to real-time basketball game video.
