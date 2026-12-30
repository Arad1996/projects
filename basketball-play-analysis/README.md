# Basketball_Play_Analysis

Teaching a computer to watch an animated basketball play, turn it into a written story, and find the most similar past play.

## How it works

1. **Video**: an animated play diagram goes in.
2. **Detection**: a fine-tuned YOLO model finds the ball, players 1–5 and screens.
3. **Tracking**: positions are saved to a CSV file.
4. **Play story**: simple distance rules find passes, dribbles, screens and shots.
5. **Matching**: RAG + LLM find the most similar offense story.

## Layout

| Path | What it holds |
|---|---|
| `notebooks/detection_process.ipynb` | Tracks objects in a video, saves positions to CSV |
| `notebooks/ball_players_screens.ipynb` | Turns the CSV into a play story |
| `notebooks/offense_model_comparison.ipynb` | Compares LLMs at finding similar plays |
| `notebooks/frame_video.ipynb` | Cuts videos into frames for labeling |
| `data/` | Sample positions CSV and play stories |
| `results/` | Test results |

Videos, images and model weights are not included.

## Run

```bash
pip install -r requirements.txt
jupyter notebook notebooks/ball_players_screens.ipynb
```

This works from the sample CSV, with no video or weights. Detection needs your own video and weights in `notebooks/`. Model comparison needs `OPENAI_API_KEY`.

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
