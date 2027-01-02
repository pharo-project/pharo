"
I evaluate code from the command line: `eval` runs an expression given as argument or on the standard input, and `st` runs a file.

```
pharo Pharo.image eval ""1 + 2""
pharo Pharo.image st code.st
```

## Interactions with other packages

*Depends on*: `Clap-Core` for the commands, and `CodeImport` to read the files.
"
Class {
	#name : 'ManifestCodeImportCommands',
	#superclass : 'PackageManifest',
	#category : 'CodeImport-Commands-Manifest',
	#package : 'CodeImport-Commands',
	#tag : 'Manifest'
}
