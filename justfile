import "secrets.just"

build: 
    cabal build 

bot: build
    cabal exec tech-telegram

# run-ngrok is just for local testing via webhook approach
# ngrok's port and host should be equal to ones in config.dhall
ngrok:
    ngrok http --url={{ngrok_host}} {{ngrok_port}}

test: build 
    cabal test