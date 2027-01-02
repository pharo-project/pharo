"
I create a stand-in for a superclass that does not exist, so that its subclasses can still be installed. The stand-in is an `UndefinedClass`, and using it signals an `UndefinedClassError`.
A class builder uses me only when it receives `useUndefinedClass`.

## Interactions with other packages

*Depends on*: `Shift-ClassBuilder`. My `UndefinedClassClassResolver` replaces its way to find a superclass.
"
Class {
	#name : 'ManifestUndefinedClasses',
	#superclass : 'PackageManifest',
	#category : 'UndefinedClasses-Manifest',
	#package : 'UndefinedClasses',
	#tag : 'Manifest'
}
