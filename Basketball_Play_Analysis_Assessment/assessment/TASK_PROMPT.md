# Long-horizon task prompt

Build an installable, reusable Python backend and command-line tool that processes basketball play videos using the existing YOLO-based detection and tracking workflow, producing an annotated video, a `player_positions.csv` containing the existing `frame`, `time_seconds`, `class`, `track_id`, `x`, `y`, and `confidence` fields, and a structured play-story text file that remains compatible with the existing offense-story retrieval workflow.

Repeated executions with identical video data, model weights, and configuration must reuse valid completed processing results, while changes to any relevant input must not produce stale outputs, and interrupted or concurrent executions must recover without treating incomplete artifacts as completed or corrupting previously completed results.

The generated play stories must maintain chronological consistency between player movements, ball possession, passes, shots, and screens, preserve genuinely simultaneous actions within the same time step, distinguish multiple simultaneous screen detections, and avoid inventing basketball events or player movements when the underlying tracking observations are missing or insufficient.
