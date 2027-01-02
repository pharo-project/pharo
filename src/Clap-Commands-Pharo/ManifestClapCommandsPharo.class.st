"
I hold the general commands of the Pharo command line that are written with Clap: `save`, which saves the image under a new name, and `perform`, which sends a message to a class or a global.
The other commands are in the package of what they run, such as `CodeImport-Commands` and `Metacello-CommandLine`.
`perform` is useful in an image without compiler, as during the bootstrap.
"
Class {
	#name : 'ManifestClapCommandsPharo',
	#superclass : 'PackageManifest',
	#category : 'Clap-Commands-Pharo-Manifest',
	#package : 'Clap-Commands-Pharo',
	#tag : 'Manifest'
}
