"
I hold the mails: `MailMessage` represents a message with its fields, its body and its parts, and `MailAddressParser` reads lists of addresses.

*Depends on*:
- `Network-MIME`, to decode the fields and the bodies.
- `Network-Protocols`: I extend its `SMTPClient` to send a `MailMessage`, with `SMTPClient deliver: aMailMessage usingServer: aServerName`.
"
Class {
	#name : 'ManifestNetworkMail',
	#superclass : 'PackageManifest',
	#category : 'Network-Mail-Manifest',
	#package : 'Network-Mail',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestNetworkMail class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
