"
I hold the objects that represent the system: the image, its environment, the virtual machine and the queries over the code.

## Entry points

- `Smalltalk` is the instance of `SmalltalkImage`: it gives access to the globals, the virtual machine, the tools and the snapshot.
- `SystemEnvironment` holds the classes and the globals of an environment. Prefer `self class environment` to `Smalltalk globals`.
- `SystemNavigation default` finds the senders, the implementors and the references. In an object, use `self systemNavigation`.
- `VirtualMachine` answers the parameters and the statistics of the VM.
- `SystemBuildInfo` tells which packages belong to the Pharo release, and whether the bootstrap is finished.

## Interactions with other packages

*Used by*: almost all the tools, and by `OpalCompiler-Core` to find the globals.

## Platform and loading

I am loaded by the bootstrap.
"
Class {
	#name : 'ManifestSystemSupport',
	#superclass : 'PackageManifest',
	#category : 'System-Support-Manifest',
	#package : 'System-Support',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemSupport class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive' #'System-Platforms')
]

{ #category : 'code-critics' }
ManifestSystemSupport class >> ruleBadMessageRule2V1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#SystemEnvironment #poolUsers #false)) #'2021-11-02T17:56:27.52638+01:00') #(#(#RGMethodDefinition #(#SystemEnvironment #fillCaches #false)) #'2021-11-02T17:58:27.713429+01:00') )
]

{ #category : 'code-critics' }
ManifestSystemSupport class >> ruleClassNameInSelectorRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'Author class' #useAuthor:during: #true)) #'2020-06-15T21:10:09.714675+02:00') )
]

{ #category : 'code-critics' }
ManifestSystemSupport class >> ruleInconsistentMethodClassificationRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#SystemEnvironment #at:put: #false)) #'2021-11-02T18:04:16.398839+01:00') #(#(#RGMethodDefinition #(#SystemEnvironment #removeKey:ifAbsent: #false)) #'2021-11-02T18:06:16.506535+01:00') )
]
