# Provider probes

Test calls that show what voice providers do where their documentation doesn't say. Each scenario is a call tree, what
the caller does step by step, and the facts to read off the call. A run makes real calls from Chrome, with the
provider's browser SDK, so it needs no phone or phone number. It costs a few cents a call.

[REPORT.md](REPORT.md) is what the last runs saw. It is rendered from [results](results), one file per provider, where a
run replaces the results of the scenarios it ran.

This isn't part of the tests or CI. Run it by hand, from the repository's root. It needs Chrome, and an
[ngrok](https://ngrok.com) account, whose token is in `NGROK_AUTHTOKEN` or in ngrok's own configuration. Its native
library is set in `bleep.yaml` for Linux on x86-64; on another machine, change its classifier.

    bleep run provider-probes -- --provider twilio --twilio-profile <Twilio CLI profile> [--times <n>] [<scenario>...]
    bleep run provider-probes -- --provider telnyx [--times <n>] [<scenario>...]

Telnyx's API key is `TELNYX_API_KEY`. The repository's `mise.toml` sets it, with any other variable, from `.env` at the
repository's root, which git ignores. A Telnyx account also needs an enabled outbound voice profile, which the
temporary connection uses to call the app.

With no scenarios, it runs them all. It creates a temporary app at the provider, and deletes it at the end, with the
recordings and transcriptions that the provider's requests named. If it can't, it says `NOT CLEANED UP`. A recording
that no request named, such as one from a call that failed before the provider sent its status, isn't deleted, and
nothing says so; after a run that failed, look in the provider's account for recordings and transcriptions left behind.

To add a scenario, add an object extending `Scenario` to `Scenario.all`. What the caller says is a recording in
[clips](clips): any text-to-speech output that a transcription gets right, compressed with
`ffmpeg -i clip.wav -c:a libopus -b:a 24k <name>.ogg`. To add a provider, add a class extending
`Provider` whose companion extends `Provider.Kind` to `Provider.kinds`, and a function to `connect` in
[caller.html](caller.html).
