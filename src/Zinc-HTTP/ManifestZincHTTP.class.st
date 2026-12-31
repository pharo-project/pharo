"
I hold Zinc HTTP Components, the HTTP client and server of Pharo.

## Entry points

```smalltalk
ZnClient new get: 'https://pharo.org'
```

```smalltalk
ZnServer startDefaultOn: 1701.
ZnClient new get: 'http://localhost:1701'.
ZnServer stopDefault
```

- `ZnClient` builds requests, sends them and reads the responses, with the sessions, the cookies, the redirections and the authentication.
- `ZnServer` listens on a port and gives each request to its delegate. `ZnManagingMultiThreadedServer` is the most complete one.
- `ZnRequest` and `ZnResponse` are the messages, and `ZnEntity` their content.
- `ZnLogEvent` is the superclass of what the client and the server announce about their work.

## Interactions with other packages

*Depends on*:
- `Zinc-Resource-Meta-Core`, for the URLs, the MIME types and the options.
- `Zinc-Character-Encoding-Core`, to read and write text.
- `Network-Kernel`, for the sockets.

*Used by*: `MonticelloRemoteRepositories`, `Zinc-HTTP-Graphics`, and tools such as `NewTools-Playground`.

*Must not depend on*:
- `Display`: what decodes images is in `Zinc-HTTP-Graphics`.
- `Zodiac-Core`: `ZnNetworkingUtils` finds its classes by name. Without them, HTTPS does not work.

## Extension points

- A server delegate is any object that answers a `ZnResponse` to `handleRequest:`. `ZnDefaultServerDelegate` and `ZnDispatcherDelegate` are examples, and `Zinc-HTTP-Examples` holds more.
- `ZnUrlOperation` is subclassed to add an operation on the URLs of a scheme, as I do for `retrieveContents`.
"
Class {
	#name : 'ManifestZincHTTP',
	#superclass : 'PackageManifest',
	#category : 'Zinc-HTTP-Manifest',
	#package : 'Zinc-HTTP',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestZincHTTP class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]

{ #category : 'code-critics' }
ManifestZincHTTP class >> ruleNotEliminationRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#ZnMimePart #hasHeaders #false)) #'2024-03-23T16:05:34.582387+01:00') )
]
