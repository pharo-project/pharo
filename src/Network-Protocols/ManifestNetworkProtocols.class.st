"
I hold the clients of the old text protocols: `SMTPClient` to send mails, `POP3Client` to receive them and `FTPClient` to transfer files.
HTTP is in `Zinc-HTTP`.

## Interactions with other packages

*Depends on*: `Network-Kernel`, for the connections.

*Used by*:
- `Network-Mail`, to send its messages.
- `Zodiac-Extra`, which subclasses the mail clients to encrypt the connection.
- `MonticelloRemoteRepositories`, for its FTP repositories.

## Extension points

`ProtocolClient` is subclassed to write another client, and `TelnetProtocolClient` when the server answers with a numeric code at the start of the line, as SMTP and FTP do.
"
Class {
	#name : 'ManifestNetworkProtocols',
	#superclass : 'PackageManifest',
	#category : 'Network-Protocols-Manifest',
	#package : 'Network-Protocols',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestNetworkProtocols class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Character-Encoding-Core')
]
