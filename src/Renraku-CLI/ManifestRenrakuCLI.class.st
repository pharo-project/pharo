"
I check the quality rules from the command line, to use them in continuous integration. I print one line for each critique.

```
pharo Pharo.image lint 'MyProject.*' --fail-on-critique
```

In the image, `ReLintRunner` does the same and answers the critiques:

```smalltalk
(ReLintRunner packages: { 'Renraku-CLI' asPackage }) critiques
```

## Interactions with other packages

*Depends on*: `Renraku` for the rules and `Clap-Core` for the command.
"
Class {
	#name : 'ManifestRenrakuCLI',
	#superclass : 'PackageManifest',
	#category : 'Renraku-CLI-Manifest',
	#package : 'Renraku-CLI',
	#tag : 'Manifest'
}
