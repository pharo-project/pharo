"
I encode and decode data in the MIME formats used by mails and by many text protocols: Base64 and quoted-printable.
The usual way to use me is a message to a string or a byte array: `base64Encoded`, `base64Decoded`, `decodeQuotedPrintable` or `decodeMimeHeader`.

*Used by*: `Network-Kernel`, `Network-Mail`, and any package that writes binary data as text, such as `Graphics-Files`.

`ZnBase64Encoder`, in `Zinc-Character-Encoding-Core`, is another Base64 encoder, with more options.
"
Class {
	#name : 'ManifestNetworkMIME',
	#superclass : 'PackageManifest',
	#category : 'Network-MIME-Manifest',
	#package : 'Network-MIME',
	#tag : 'Manifest'
}
