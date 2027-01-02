"
I draw how Clap matched the arguments of a command: the inspector shows this graph in the *Match graph* tab of a `ClapContext`.

*Depends on*: `Clap-Core`, for the matches, and Roassal, to draw them. This is why I am not in `Clap-Core`, which is loaded before any user interface.
"
Class {
	#name : 'ManifestClapUI',
	#superclass : 'PackageManifest',
	#category : 'Clap-UI-Manifest',
	#package : 'Clap-UI',
	#tag : 'Manifest'
}
