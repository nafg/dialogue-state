# How Twilio and Telnyx really behave

What the providers do is not always what their documentation says, or what it seems to imply. Code in this repository
has been written to solve problems that turned out not to exist, and has broken on things that no documentation
mentions. So this page lists what was **seen** in real calls.

Before changing code because of something a provider does:

1. Look for it here.
2. If it isn't here, make a test call and look. It takes a few minutes and costs a few cents. It doesn't need a phone or a
   phone number: both providers have a browser SDK, and a script can drive it.
   [This comment](https://github.com/nafg/dialogue-state/pull/198#issuecomment-7514662120) has one that was used for most
   of what is on this page.
3. Add what you saw to this page, with the date and how many times you saw it. If something here has changed, correct it.

Don't present something as known because the documentation suggests it. Say whether it is documented, inferred, or seen.

Everything below was seen on 2026-12-08, in calls made from a browser, not from a phone, unless it says that it is
documented. The counts are small. They show that something happens, not that it always does.

## When a recording ends

| | Twilio | Telnyx |
|---|---|---|
| Ended with a key | The next call request has the key in `Digits` (27 of 27) | No `Digits`, so the key is unknown (23 of 23) |
| Ended by hanging up | One more call request, with `Digits=hangup` and `CallStatus=completed` (18 of 18). A redirect in the answer is not followed. | No more call requests (11 of 11). Only the callbacks still come. |
| Ended by silence | By default after 5 seconds (documented). The next call request has no `Digits` (3 of 3). | By default never (documented) |
| Ended by `maxLength` | The next call request has `Digits=timeout` (1 of 1) | Not tested |

`Digits` is only in the first request after the recording. A redirected request doesn't have it.

If the caller ends a recording with a key, and hangs up while that request is still waiting for an answer, Twilio makes
the last request at once. So there are two requests for the same call at the same time.

## The recording's status callback

| | Twilio | Telnyx |
|---|---|---|
| Arrives | About 2 seconds after the call request (45 of 45) | At the same time as the call request, sometimes just before it. Up to 3 seconds after the recording ends. |
| A silent recording, even of less than a second | `completed` (6 of 6) | `completed` (4 of 4) |
| Says whether the call is over | No, it has no `CallStatus` | `CallStatus` is `in-progress` or `completed` |

Twilio documents a status of `absent`, for recordings that are [too short](https://www.twilio.com/docs/api/errors/16101)
or [silent](https://www.twilio.com/docs/api/errors/16102). It was never seen. For silent ones it needs an account setting
that only Twilio support can change.

## The provider's own transcription

| | Twilio | Telnyx |
|---|---|---|
| A five-second sentence | Text after 7 to 10 seconds in 10 of 20 calls, and after 12 to 119 seconds in the others | Text after 6 to 10 seconds (12 of 12) |
| A one-second recording | `failed`, within 3 seconds (5 of 5) | `completed`, after 7 to 8 seconds. Of three that said "yes", two came back empty. |
| A recording of two and a half minutes | `failed`, in less than a second (1 of 1) | `completed`, with all the text, after 51 seconds (1 of 1) |
| Five seconds of silence | `completed`, with empty text. Once after 26 seconds, once after 3. | `completed`, with empty text, after 7 seconds (1 of 1) |
| The text | As it is | Starts with `Channel 1: `. Telnyx records two channels by default. |
| `RecordingUrl` in its callback | The recording's URL | Empty (18 of 18). Only the recording's status has the URL. |
| Says whether the call is over | `CallStatus` is `in-progress` or `completed` | `CallStatus` is `in_progress` or `hung_up` |

Why Twilio sometimes takes so long isn't known.

Twilio [documents](https://www.twilio.com/docs/voice/twiml/record#transcribe) that it doesn't transcribe recordings of 2
seconds or less, or of 2 minutes or more. That doesn't mean it stays silent about them: it sends the callback, with
`TranscriptionStatus=failed`.

The two callbacks can arrive in either order. When Twilio couldn't transcribe a recording, it usually said so before it
sent the recording's own status (5 of 6).

## How long they wait for an answer

| | Twilio | Telnyx |
|---|---|---|
| A call request | 15 seconds (documented, and seen once) | At least 12 seconds (2 of 2) |
| The recording's status callback | About 30 seconds (seen once), though 15 is documented for all webhooks | At least 25 seconds (1 of 1) |

The test calls can't show when a provider gives up, because the tunnel keeps the connection open. Twilio's times are from
the errors in its own log.

## A file to play that doesn't exist

Twilio doesn't skip it. When it gets to a `<Play>` in a `<Gather>` whose URL answers 404, it says "We are sorry. An
application error has occurred. Goodbye." and hangs up (16 of 16). What comes before it is played, and a key pressed by
then still counts (2 of 2). Nothing after it happens: not the other files, the `action` request, or the verbs after the
`<Gather>`.

Twilio logs error 11200 for it, but the call's status is `completed`. Not tested: a `<Play>` outside a `<Gather>`, an app
with a fallback URL, and Telnyx.

## Whether they send a callback again

It was never seen, in about 130 callbacks.

| | Twilio | Telnyx |
|---|---|---|
| After an error from us (400 or 404) | Not sent again (7 of 7) | Not sent again (8 of 8) |
| After it gave up waiting for an answer | Not sent again (1 of 1) | Not tested |
| Documented | By default it [only tries again](https://www.twilio.com/docs/usage/webhooks/webhooks-connection-overrides) if it couldn't connect | Webhooks in general [can be duplicated](https://developers.telnyx.com/docs/development/api-fundamentals/webhooks/receiving-webhooks). It doesn't say whether that includes these callbacks. |
