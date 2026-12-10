"
I am NonInteractiveTranscriptTests
"
Class {
	#name : 'NonInteractiveTranscriptTest',
	#superclass : 'TestCase',
	#category : 'Transcript-NonInteractive-Tests',
	#package : 'Transcript-NonInteractive-Tests'
}

{ #category : 'tests' }
NonInteractiveTranscriptTest >> testAppend [
	| log transcript |
	log := 'test.log' asFileReference.
	log ensureDelete.
	transcript := NonInteractiveTranscript onFileNamed: log basename.
	transcript
		show: 'One'; newLine;
		show: 'Two'; newLine;
		close.
	transcript := NonInteractiveTranscript onFileNamed: log basename.
	transcript
		show: 'Three'; newLine;
		close.
	self assert: log contents lines equals: #('One' 'Two' 'Three').
	log ensureDelete
]

{ #category : 'tests' }
NonInteractiveTranscriptTest >> testSimple [

	| log transcript |
	log := 'test.log' asFileReference.
	log ensureDelete.
	transcript := NonInteractiveTranscript onFileNamed: log basename.
	transcript
		show: 'One';
		newLine;
		show: 'Two';
		newLine;
		show: 'Three';
		newLine;
		close.
	self assert: log contents lines equals: #( 'One' 'Two' 'Three' ).
	log ensureDelete 
]

{ #category : 'tests' }
NonInteractiveTranscriptTest >> testStderr [
	NonInteractiveTranscript stderr << 'Pharo writing to the standard error'; newLine; flush
]

{ #category : 'tests' }
NonInteractiveTranscriptTest >> testStdout [
	NonInteractiveTranscript stdout << 'Pharo writing to the standard output'; newLine; flush
]
