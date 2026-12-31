"
I let the code open a tool, such as the browser or the inspector, without a reference to its class. Another package can then replace the tool, or an image can have none.

## Entry points

`Smalltalk tools` answers the registry, a `PharoCommonTools`. Ask it for a tool by its name:

```smalltalk
Smalltalk tools toolNamed: #browser
```

## Interactions with other packages

*Used by*: the packages that open tools, through the message `tools`: I do not name them, and they do not name the tools.

*Must not depend on*: a tool. Tools register themselves.

## Extension points

A tool defines `registerToolsOn:` on its class side, and registers itself under a name with `register:as:`.
"
Class {
	#name : 'ManifestToolRegistry',
	#superclass : 'PackageManifest',
	#category : 'Tool-Registry-Manifest',
	#package : 'Tool-Registry',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestToolRegistry class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Graphics-Files' #'Kernel-CodeModel' #MenuRegistration)
]
