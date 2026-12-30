# Task rationale and expertise

## Where the expertise comes from

The task is grounded in the existing project: fine-tuned YOLO object detection, BoT-SORT tracking, frame-by-frame player and ball position extraction, and basketball-specific event interpretation. The notebooks also contain logic for possession detection, court-zone classification, simultaneous screen detections, play-story generation, and RAG-based comparison of historical offensive plays using embeddings and LLMs.

## The hard part

The hardest part is maintaining temporal consistency across multiple imperfect tracking signals. Detecting a player or basketball in an individual frame is relatively straightforward, but correctly interpreting what happened across hundreds of frames is much harder. Missing detections, tracking gaps, overlapping players, multiple screens, possession changes, and simultaneous movements can create duplicate or contradictory events even when individual detections look reasonable.

## What the model must discover

The model must understand the existing tracking-data format, how possession and screen relationships are inferred, how court coordinates become basketball zones, and how generated stories represent simultaneous actions. It must discover the dependencies between video processing, CSV generation, event interpretation, and downstream retrieval so that improving one stage does not silently break another.

## Expected failure modes

Likely failure modes include incorrect identity continuity, fabricated passes across observation gaps, duplicate events, loss of simultaneous screen detections, incorrect event ordering, stale cache reuse, and partial artifacts being mistaken for completed results. Stories may sound plausible while contradicting the tracking observations, particularly around passes, catches, possession changes, and event timing.
