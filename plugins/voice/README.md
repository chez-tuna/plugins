# voice

Turns a browser's microphone into text: words, punctuation and capitals, with the speech model's language tags removed. The page captures the audio and uploads it; a job feeds it to the model, nemotron, through chez-parakeet. When the default model is missing, the first listening asks to download it into `~/.cache/tuna/voice/` and checks its SHA-256. Needs curl and sha256sum for the download, and HTTPS or localhost for the microphone.
