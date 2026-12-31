"
I hold the access to the network: sockets, the streams over them, and the resolution of host names.

## Entry points

- `SocketStream` reads and writes on a connection like on a stream. Prefer it to `Socket`, which is the lowest level.
- `ConnectionQueue` listens on a port and collects the connections of the clients.
- `NetNameResolver` finds the address of a host.
- `NetworkSystemSettings` holds the settings of the network, mostly those of the HTTP proxy.
- `NetworkError` is the superclass of the network errors, such as `ConnectionTimedOut` and `ConnectionClosed`.

## Interactions with other packages

*Depends on*: `Network-MIME`, to encode the user and the password of the proxy.

*Used by*: `Zinc-HTTP` for HTTP, `Zodiac-Core` for the encrypted connections, and `Network-Protocols` for the mail and FTP clients.
"
Class {
	#name : 'ManifestNetworkKernel',
	#superclass : 'PackageManifest',
	#category : 'Network-Kernel-Manifest',
	#package : 'Network-Kernel',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestNetworkKernel class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization' #'Transcript-NonInteractive' #'Zinc-Character-Encoding-Core')
]

{ #category : 'code-critics' }
ManifestNetworkKernel class >> ruleRBRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'HTTPProgress class' #example #true)) #'2019-07-05T10:28:44.466329+02:00') )
]
