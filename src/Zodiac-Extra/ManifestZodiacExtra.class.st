"
I hold the mail clients that work over an encrypted connection: `ZdcSecureSMTPClient` to send mails and `ZdcSecurePOP3Client` to receive them. Their class comments show how to use them.

*Depends on*: `Network-Protocols`, whose clients I subclass, and `Zodiac-Core`, for the encryption.
"
Class {
	#name : 'ManifestZodiacExtra',
	#superclass : 'PackageManifest',
	#category : 'Zodiac-Extra-Manifest',
	#package : 'Zodiac-Extra',
	#tag : 'Manifest'
}
