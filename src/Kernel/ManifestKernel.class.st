"
I hold the objects that every Pharo program needs before anything else runs: `Object`, booleans, numbers, `nil`, exceptions, processes, delays and message sends.
The objects that describe code (classes, methods, packages, variables) are in `Kernel-CodeModel`.

## Interactions with other packages

*Depends on*:
- `Kernel-CodeModel`, for the classes of my own objects and their methods. We need each other: neither of us loads alone.
- The `Collections-*` packages of the bootstrap, such as `Collections-Strings` and `Collections-Sequenceable`.
- `System-Finalization`, for the finalization messages of `Object`.
- `Multilingual-Encodings`, for the character set of `Character`.

*Used by*: every other package.

*Must not depend on*:
- `Traits`: I am part of the first image of the bootstrap, and traits are loaded later. Their support plugs in from outside.
- `OpalCompiler-Core`: the compiler is loaded over me, in binary form.
- Any user interface.

## Extension points

- `DynamicVariable` and `ProcessLocalVariable` are subclassed to define values that depend on the running process.
- `ExecutionEnvironment` is subclassed to change how a process handles errors and forks, such as during a test run.
"
Class {
	#name : 'ManifestKernel',
	#superclass : 'PackageManifest',
	#category : 'Kernel-Manifest',
	#package : 'Kernel',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestKernel class >> dependencies [
	^ #(#'System-Announcements' #'Collections-Strings' #'Collections-Unordered' #'Collections-Streams' #Files #'Collections-Abstract' #'Collections-Native' #'Collections-Support' #'System-Support' #'Multilingual-Encodings' #'Collections-Sequenceable' #'NewValueHolder-Core' #Compiler #'OpalCompiler-Core' #'System-Finalization' #Traits #'Collections-Weak' #UIManager)
]

{ #category : 'meta-data - dependency analyser' }
ManifestKernel class >> manuallyResolvedDependencies [

	^ #( #'Shift-ClassBuilder' )
]

{ #category : 'meta data' }
ManifestKernel class >> packageName [
	^ #Kernel
]

{ #category : 'code-critics' }
ManifestKernel class >> ruleRBBadMessageRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'Delay class' #delaySchedulerClass: #true)) #'2016-12-07T10:58:09.403079+08:00') #(#(#RGMethodDefinition #(#'Character class' #constantNameFor: #true)) #'2019-01-28T20:56:52.112604+01:00') )
]

{ #category : 'code-critics' }
ManifestKernel class >> ruleRBRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'Character class' #allByteCharacters #true)) #'2019-01-28T20:55:28.683846+01:00') )
]

{ #category : 'code-critics' }
ManifestKernel class >> ruleReDeadMethodV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'Character class' #characterSet: #true)) #'2019-01-28T20:56:23.286894+01:00') )
]
