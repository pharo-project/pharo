"
I am signalled when a class modification gives up its commit (`ShClassModification>>#commit`). The classes and their instances are as they were. Either:

- At each of its attempts to replace the class, code that is not the one of the class installer, mostly the code of a slot, created or changed instances of the class that need this code again.
- The critical section failed: an instance does not fit in the new layout of the class, for example. `#exception` answers what was signalled there. It keeps a copy of its stack (`Exception>>#freeze`): `error exception debug` opens a debugger where it was signalled.

## Variables

### Instance variables

- **exception** (`Exception`): what made the critical section fail. nil when the attempts ran out.
"
Class {
	#name : 'ShClassModificationInterruptedError',
	#superclass : 'Error',
	#instVars : [
		'exception'
	],
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'instance creation' }
ShClassModificationInterruptedError class >> signalFor: anException [

	^ self new
		  exception: anException;
		  signal: 'The critical section of the class modification failed: ' , anException description
]

{ #category : 'instance creation' }
ShClassModificationInterruptedError class >> signalFor: aClass attempts: aNumber [

	^ self signal: ('The modification of {1} changed nothing: at each of its {2} attempts to replace the class, instances were created or changed while the code of the slots ran' format: {
		   aClass name.
		   aNumber })
]

{ #category : 'accessing' }
ShClassModificationInterruptedError >> exception [

	^ exception
]

{ #category : 'accessing' }
ShClassModificationInterruptedError >> exception: anException [

	exception := anException
]
