"
I hold small traits that any package can use to complete the protocol of its classes: `TComparable` from `<`, `=` and `hash`, `TIsEmpty` from `isEmpty`, `TProperties` for objects that hold properties.
The implementation of the traits themselves is in the package `Traits`, not in me.

## Interactions with other packages

*Depends on*: `Traits`, which must be loaded before me.

*Used by*: `Calypso-NavigationModel`, `NECompletion` and `NewTools-FileBrowser` for their own classes. The tests of the tools also use my traits as examples.

## Design Rationale

I am not part of the kernel despite my name, because the kernel is built without traits. The classes of `Kernel` and `Kernel-CodeModel` cannot use me.
"
Class {
	#name : 'ManifestKernelTraits',
	#superclass : 'PackageManifest',
	#category : 'Kernel-Traits-Manifest',
	#package : 'Kernel-Traits',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestKernelTraits class >> ruleBetweenAndRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#TComparable #between:and: #false)) #'2020-05-02T12:57:07.451697+02:00') )
]

{ #category : 'code-critics' }
ManifestKernelTraits class >> ruleMinMaxRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#TComparable #min: #false)) #'2023-11-20T22:41:18.539887+01:00') )
]

{ #category : 'code-critics' }
ManifestKernelTraits class >> ruleNotEliminationRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#TComparable #'<=' #false)) #'2020-05-02T12:57:13.088697+02:00') #(#(#RGMethodDefinition #(#TIsEmpty #isNotEmpty #false)) #'2023-11-20T22:38:50.444209+01:00') )
]
