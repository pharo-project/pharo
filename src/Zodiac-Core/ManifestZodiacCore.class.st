"
I hold Zodiac, the encrypted connections of Pharo: socket streams that speak SSL/TLS, for HTTPS and the other secure protocols.

## Entry points

- `ZdcSecureSocketStream` is the encrypted stream. A client sends it `connect` before using it, and a server `accept`.
- `ZdcSocketStream` is the same without encryption: a binary stream over a socket, faster than `SocketStream`.
- `ZdcPluginSSLSession` does the encryption, through a plugin of the virtual machine.

## Interactions with other packages

*Depends on*: `Network-Kernel`, for the sockets.

*Used by*: `Zinc-HTTP`, which finds my classes by name when I am loaded, and `Zodiac-Extra`.

## Platform and loading

The virtual machine must have the SSL plugin. Without it, `ZdcPluginMissing` is signaled.
"
Class {
	#name : 'ManifestZodiacCore',
	#superclass : 'PackageManifest',
	#category : 'Zodiac-Core-Manifest',
	#package : 'Zodiac-Core',
	#tag : 'Manifest'
}
