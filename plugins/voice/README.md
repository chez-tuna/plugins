# voice

Turns a browser's microphone into text: words, punctuation and capitals, with the speech model's language tags removed. The page captures the audio and uploads it; a job feeds it to the model, nemotron, through chez-parakeet. When the model is missing, the first listening has `downloads` ask to fetch it and check its SHA-256. Needs HTTPS or localhost for the microphone.
