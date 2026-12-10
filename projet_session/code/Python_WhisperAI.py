# Installation Whisper
pip install -U openai-whisper

# On doit importer Whisper pour l'utiliser dans Positron
import whisper
model = whisper.load_model("turbo")

# Code pour transcrire l'audio choisi en français
result = model.transcribe("/Users/antoinedesrosiers/Downloads/Rau_ze_H.mp3", language="French", fp16=False, verbose=True)

# Création d'un fichier Markdown (ou remplacez .md par .qmd)
with open("Transcription_Rau-ze_H.md", "w", encoding="utf-8") as f:
    f.write("# Transcription_Rau-ze_H\n\n")
    f.write(result["text"])

import os
print(os.path.abspath("Transcription_Rau-ze_H.md"))
