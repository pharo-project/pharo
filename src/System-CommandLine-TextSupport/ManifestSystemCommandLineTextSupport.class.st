"
I print styled texts in a terminal. I extend `VTermOutputDriver`, of `System-CommandLineHandler`, with the 256 colors of XTerm and with `VTermOutputDriver class>>#printText:`, which keeps the colors and the emphasis of a `Text`.
I am separated from `System-CommandLineHandler` because I need `Colors`, which the kernel does not have.
"
Class {
	#name : 'ManifestSystemCommandLineTextSupport',
	#superclass : 'PackageManifest',
	#category : 'System-CommandLine-TextSupport-Manifest',
	#package : 'System-CommandLine-TextSupport',
	#tag : 'Manifest'
}
