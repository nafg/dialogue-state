# How voice providers behave

Seen in test calls made from a browser, by `provider-probes`. Rendered from the files in `results`; don't edit it
by hand. A count shows that something happens, not that it always will.

## A recording ended by a key

The app asks for a recording, without a transcription, that # ends. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park." and presses #.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Digits in the next call request | # (3 of 3) | none (3 of 3) |
| Seconds from the next call request to the recording's status callback | 2.1 s (3 of 3) | 0.0 s (2 of 3); -0.1 s (1 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A recording ended by hanging up

The app asks for a recording, without a transcription, that # ends. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park." and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Call requests after hanging up | 1: Digits=hangup (3 of 3) | none (3 of 3) |
| CallStatus in the recording's status callback | none (3 of 3) | completed (3 of 3) |
| Seconds from hanging up to the recording's status callback | 2.2 s (3 of 3) | 0.5 s (1 of 3); 1.9 s (1 of 3); 0.4 s (1 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A recording ended by silence

The app asks for a recording, without a transcription, that # ends. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park.", waits 12 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Call request during the silence | no Digits (3 of 3) | none (3 of 3) |
| Seconds from the end of the sentence to the call request | 4.8 s (2 of 3); 4.9 s (1 of 3) | didn't happen (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A recording ended by its maximum length

The app asks for a recording of at most 2 seconds, without a transcription. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park.", waits 3 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Digits in the next call request | timeout (3 of 3) | none (3 of 3) |
| Seconds from the start of the sentence to the next call request | 1.5 s (3 of 3) | 2.9 s (1 of 3); 1.6 s (1 of 3); 1.7 s (1 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A recording ended by a key, and the caller hanging up right after

The app asks for a recording, without a transcription, that # ends. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park.", presses #, waits 0.7 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Call requests after the key | 2: Digits=#, Digits=# (3 of 3) | none (2 of 3); 1: no Digits (1 of 3) |
| Their CallStatus | in-progress, completed (3 of 3) | no requests (2 of 3); in-progress (1 of 3) |
| Seconds between the first two of them | 0.5 s (3 of 3) | didn't happen (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A silent recording of less than a second

The app asks for a recording, without a transcription, that # ends. The caller waits for the beep, waits 0.5 seconds and presses #.

|  | Twilio | Telnyx |
| --- | --- | --- |
| RecordingStatus in the recording's status callback | completed (3 of 3) | completed (3 of 3) |
| RecordingDuration in the recording's status callback | 1 (3 of 3) | 0 (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A transcription of a sentence

The app asks for a recording, transcribed by the provider, that # ends. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park." and presses #.

|  | Twilio | Telnyx |
| --- | --- | --- |
| TranscriptionStatus | completed (3 of 3) | completed (3 of 3) |
| TranscriptionText | "The weather is very nice today, so I am going for a walk in the park." (3 of 3) | "Channel 1: the weather is very nice today so I am going for a walk in the park" (3 of 3) |
| Seconds from the key to the transcription callback | 6.0 s (2 of 3); 7.3 s (1 of 3) | 8.0 s (1 of 3); 7.9 s (1 of 3); 7.2 s (1 of 3) |
| RecordingUrl in the transcription callback | a URL (3 of 3) | empty (3 of 3) |
| CallStatus in the transcription callback | in-progress (3 of 3) | in_progress (3 of 3) |
| Digits in the redirected call requests | none (3 of 3) | none (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A transcription of one word

The app asks for a recording, transcribed by the provider, that # ends. The caller waits for the beep, says "Yes." and presses #.

|  | Twilio | Telnyx |
| --- | --- | --- |
| TranscriptionStatus | failed (3 of 3) | completed (3 of 3) |
| TranscriptionText | none (3 of 3) | "Channel 1: yes" (3 of 3) |
| Seconds from the key to the transcription callback | 1.3 s (2 of 3); 0.5 s (1 of 3) | 7.4 s (2 of 3); 14.4 s (1 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A transcription of silence

The app asks for a recording, transcribed by the provider, that # ends. The caller waits for the beep, waits 4 seconds and presses #.

|  | Twilio | Telnyx |
| --- | --- | --- |
| TranscriptionStatus | completed (2 of 3); failed (1 of 3) | completed (3 of 3) |
| TranscriptionText | "" (2 of 3); none (1 of 3) | "" (3 of 3) |
| Seconds from the key to the transcription callback | 2.7 s (1 of 3); 1.0 s (1 of 3); 2.5 s (1 of 3) | 6.7 s (1 of 3); 8.3 s (1 of 3); 7.4 s (1 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A menu with a file to play that doesn't exist

The app asks for a key, by saying something and playing a file that doesn't exist, and goes on after 3 seconds without one. The caller waits 10 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Call requests after the first | 0 (3 of 3) | 0 (3 of 3) |
| The call ended before the caller hung up | yes (3 of 3) | yes (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A menu with a file to play that doesn't exist: the control, without the file

The app asks for a key, by saying something, and goes on after 3 seconds without one. The caller waits 10 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Call requests after the first | 1 (3 of 3) | 0 (3 of 3) |
| The call ended before the caller hung up | yes (3 of 3) | yes (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A status callback answered with 404

The app asks for a recording that # ends, and answers its status callback with 404. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park.", presses #, waits 3 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Recording status callbacks in the 60 seconds from the first | 1 (3 of 3) | 1 (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A status callback answered with 500

The app asks for a recording that # ends, and answers its status callback with 500. The caller waits for the beep, says "The weather is very nice today, so I am going for a walk in the park.", presses #, waits 3 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Recording status callbacks in the 60 seconds from the first | 1 (3 of 3) | 1 (3 of 3) |
| Last run | 2026-12-09, 3 calls | 2026-12-09, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A file to play from the app's own server

The app plays a file that it serves itself, and says something. The caller waits 8 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| Requests for the file | 1 (1 of 1) | not run |
| X-Twilio-Signature on the requests for the file | yes (1 of 1) | not run |
| X-Twilio-Signature on the other requests | yes (1 of 1) | not run |
| Headers of the requests for the file | accept, accept-encoding, cache-control, content-length, host, i-twilio-idempotency-token, referer, user-agent, x-egress-region, x-forwarded-for, x-forwarded-host, x-forwarded-proto, x-home-region, x-twilio-requestid, x-twilio-signature (1 of 1) | not run |
| Last run | 2026-12-13, 1 call | not run |
| Account settings | none, so Twilio's defaults | not run |

## A file to play: an MP3 file (the control), served as audio/mpeg

The app plays an MP3 file (the control) of a tone of 440 Hz for 4 seconds, served as audio/mpeg, then a WAV file of a tone of 880 Hz, and waits 15 seconds. The caller waits 10 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| The file's tone (440 Hz) | 4.0 s (3 of 3) | 4.2 s (3 of 3) |
| Other sound before the next file's tone | none (3 of 3) | none (3 of 3) |
| The next file's tone (880 Hz) | heard (3 of 3) | heard (3 of 3) |
| The call ended before the caller hung up | no (3 of 3) | no (3 of 3) |
| Alerts about the file | none (3 of 3) | not checked (3 of 3) |
| Last run | 2026-12-17, 3 calls | 2026-12-17, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A file to play: an .m4a file (AAC in MP4), served as audio/mp4

The app plays an .m4a file (AAC in MP4) of a tone of 440 Hz for 4 seconds, served as audio/mp4, then a WAV file of a tone of 880 Hz, and waits 15 seconds. The caller waits 10 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| The file's tone (440 Hz) | none (3 of 3) | none (3 of 3) |
| Other sound before the next file's tone | 1.9 s (3 of 3) | 3.0 s (2 of 3); 2.9 s (1 of 3) |
| The next file's tone (880 Hz) | heard (3 of 3) | not heard (3 of 3) |
| The call ended before the caller hung up | no (3 of 3) | yes (3 of 3) |
| Alerts about the file | 12300 Invalid Content-Type (3 of 3) | not checked (3 of 3) |
| Last run | 2026-12-17, 3 calls | 2026-12-17, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A file to play: an .m4a file (AAC in MP4), served as audio/x-m4a

The app plays an .m4a file (AAC in MP4) of a tone of 440 Hz for 4 seconds, served as audio/x-m4a, then a WAV file of a tone of 880 Hz, and waits 15 seconds. The caller waits 10 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| The file's tone (440 Hz) | none (3 of 3) | 4.0 s (3 of 3) |
| Other sound before the next file's tone | 1.8 s (3 of 3) | none (3 of 3) |
| The next file's tone (880 Hz) | heard (3 of 3) | heard (3 of 3) |
| The call ended before the caller hung up | no (3 of 3) | no (3 of 3) |
| Alerts about the file | 12300 Invalid Content-Type (3 of 3) | not checked (3 of 3) |
| Last run | 2026-12-17, 3 calls | 2026-12-17, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |

## A file to play: an .m4a file (AAC in MP4), served as audio/mpeg

The app plays an .m4a file (AAC in MP4) of a tone of 440 Hz for 4 seconds, served as audio/mpeg, then a WAV file of a tone of 880 Hz, and waits 15 seconds. The caller waits 10 seconds and hangs up.

|  | Twilio | Telnyx |
| --- | --- | --- |
| The file's tone (440 Hz) | none (3 of 3) | none (3 of 3) |
| Other sound before the next file's tone | 3.5 s (2 of 3); 3.3 s (1 of 3) | 3.0 s (1 of 3); 3.1 s (1 of 3); 2.9 s (1 of 3) |
| The next file's tone (880 Hz) | not heard (3 of 3) | not heard (3 of 3) |
| The call ended before the caller hung up | yes (3 of 3) | yes (3 of 3) |
| Alerts about the file | 11200 HTTP retrieval failure; 12300 Invalid Content-Type (3 of 3) | not checked (3 of 3) |
| Last run | 2026-12-17, 3 calls | 2026-12-17, 3 calls |
| Account settings | none, so Twilio's defaults | not checked |
