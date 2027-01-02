"
I help to instrument methods, that is to run extra code when they are called, without entering an endless loop when the extra code calls instrumented methods itself.

- A process knows its meta level: `runInMetaLevel:` runs a block one level higher, and `isActiveInMetaLevel:` says if the instrumentation must run.
- The messages that start with `ins`, such as `insEnsure:` and `insIsEqual:`, are copies of system messages, for the code that must not call instrumented methods.
- Never instrument a method that has the pragma `<noInstrumentation>`.

The library [MethodProxies](https://github.com/pharo-contributions/MethodProxies) is an example of use.

## Interactions with other packages

*Used by*: `Reflectivity`, to run its links in a meta level.

## Design Rationale

I am small and have no dependency but `Kernel`, because all my code can run inside the instrumentation of any method.
"
Class {
	#name : 'ManifestInstrumentation',
	#superclass : 'PackageManifest',
	#category : 'Instrumentation-Manifest',
	#package : 'Instrumentation',
	#tag : 'Manifest'
}
