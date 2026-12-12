"
I am the deprecation signaled when a method reads a `DeprecatedVariable`, an alias of a class. I behave as `Deprecation` does (the reaction and rewriting settings, the compatibility period of PHEP-0004, the rewriting of the reading method), with two differences: whether I belong to the kernel is decided by the package of the class, not by the method that signals me (`DeprecatedVariable>>read`), and my text names the alias rather than a method.

## Life cycle

1. `DeprecatedVariable>>read` creates and signals me, with the rule replacing the old name by the new one.
2. The reaction and rewriting strategies of `Deprecation` handle me, unless a handler does first.
"
Class {
	#name : 'VariableDeprecation',
	#superclass : 'Deprecation',
	#instVars : [
		'variable'
	],
	#category : 'Deprecation-Exceptions',
	#package : 'Deprecation',
	#tag : 'Exceptions'
}

{ #category : 'compatibility period' }
VariableDeprecation >> isKernel [
	"PHEP-0004: whether the class I am an alias of belongs to the kernel. My context is that of DeprecatedVariable>>read, which says nothing about it"

	^ self isKernelPackageNamed: variable value package name
]

{ #category : 'accessing' }
VariableDeprecation >> messageText [

	^ String streamContents: [ :stream |
		  self shouldTransform ifTrue: [ stream nextPutAll: 'Automatic deprecation caller rewrite: ' ].
		  stream
			  nextPutAll: 'The name ';
			  nextPutAll: variable name;
			  nextPutAll: ' used in ';
			  nextPutAll: self sendingMethodName;
			  nextPutAll: ' has been deprecated. ';
			  nextPutAll: explanationString ]
]

{ #category : 'accessing' }
VariableDeprecation >> variable [

	^ variable
]

{ #category : 'accessing' }
VariableDeprecation >> variable: aDeprecatedVariable [

	variable := aDeprecatedVariable
]
