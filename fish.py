#!venv/bin/python
import sys
import os
from gradio_client import Client, handle_file


client = Client("http://127.0.0.1:7860/")
result = client.predict(
        text=" ".join(sys.argv[1:]),
		normalize=False,
		reference_id="Hello!!",
		reference_audio=handle_file('https://github.com/gradio-app/gradio/raw/main/test/test_files/audio_sample.wav'),
		reference_text="",
		max_new_tokens=0,
		chunk_length=200,
		top_p=0.7,
		repetition_penalty=1.2,
		temperature=0.7,
		seed=0,
		use_memory_cache="on",
		api_name="/partial"
)
os.system(f"aplay {result[0]}")
