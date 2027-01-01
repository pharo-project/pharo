"
I install `.mcz` files, the archives of Monticello, from the tools that show files.
`MczInstaller` does it, and asks for a confirmation when a dependency of the package is missing.

```smalltalk
MczInstaller installFileNamed: 'MyProject-Core-Author.1.mcz'
```

*Depends on*: `System-FileRegistry`, to declare what can be done with a `.mcz` file.
"
Class {
	#name : 'ManifestMonticelloFileServices',
	#superclass : 'PackageManifest',
	#category : 'MonticelloFileServices-Manifest',
	#package : 'MonticelloFileServices',
	#tag : 'Manifest'
}
