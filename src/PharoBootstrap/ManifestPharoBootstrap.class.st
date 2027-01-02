"
I build a Pharo image from its sources, without starting from an existing image of the same version.
I run in the host image of the bootstrap, and I am not loaded in Pharo. `BaselineOfPharoBootstrapProcess` loads me, and `bootstrap/README.md` describes the whole process.

## Entry points

`PBBootstrap` drives the build. It reads the packages of the kernel from `BaselineOfPharoBootstrap`, makes a Ring model of them, and gives it to a `PBAbstractImageBuilder`, which creates the objects of the new image and writes the image file.
`PBBootstrap class>>#fromCommandLine` is what the scripts of the bootstrap use.

## Interactions with other packages

*Depends on*:
- Espell, which simulates the virtual machine that holds the new objects. The host image contains it.
- The Ring packages, for the model of the code.
- Hermes, to export in binary form the packages loaded after the kernel.

`PharoBootstrap-Initialization` is my counterpart in the new image: it finishes the work at the first start.
"
Class {
	#name : 'ManifestPharoBootstrap',
	#superclass : 'PackageManifest',
	#category : 'PharoBootstrap-Manifest',
	#package : 'PharoBootstrap',
	#tag : 'Manifest'
}
