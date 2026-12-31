"
I add the STON notation of classes that `STON-Core` does not know: `Color`, `Text`, `RunArray`, `ZnUrl`, `ZnMimeType`, `SHStyleElement` and `DefaultSortFunction`.
I am apart so that `STON-Core` loads early, with Monticello, without the packages of these classes.
"
Class {
	#name : 'ManifestSTONExtensions',
	#superclass : 'PackageManifest',
	#category : 'STON-Extensions-Manifest',
	#package : 'STON-Extensions',
	#tag : 'Manifest'
}
