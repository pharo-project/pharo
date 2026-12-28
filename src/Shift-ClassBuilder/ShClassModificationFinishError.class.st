"
I am signalled at the end of a class modification (`ShClassModification>>#finish`) when steps that run once the classes are replaced failed: a subscriber to the announcements, a builder enhancer, or the writing of the sources for example. The classes are replaced and consistent; the steps after a failed one ran.

I hold the errors, in the order they were signalled. Each one keeps a copy of its stack (`Exception>>#freeze`): `error debug` opens a debugger where it was signalled.

The caller of the class installer sees me, not the errors that I hold:

- It cannot resume me to go on after a failed step: the next ones ran already.
- An assertion that fails in a subscriber is one of my errors: a test gets an error, not a failure.
- The debugger opens on the end of the modification. `errors first debug` opens it on the failed step.

## Variables

### Instance variables

- **errors** (`Collection` of `Exception`): the errors of the failed steps.
"
Class {
	#name : 'ShClassModificationFinishError',
	#superclass : 'Error',
	#instVars : [
		'errors'
	],
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'signalling' }
ShClassModificationFinishError class >> signalFor: aCollectionOfErrors [

	^ self new
		  errors: aCollectionOfErrors;
		  signal: ('The class modification is applied, but {1} of its last steps failed: {2}' format: {
			   aCollectionOfErrors size.
			   ((aCollectionOfErrors collect: [ :error | error description ]) joinUsing: '; ') })
]

{ #category : 'accessing' }
ShClassModificationFinishError >> errors [
	"The errors of the failed steps, in the order they were signalled"

	^ errors
]

{ #category : 'accessing' }
ShClassModificationFinishError >> errors: aCollection [

	errors := aCollection
]
