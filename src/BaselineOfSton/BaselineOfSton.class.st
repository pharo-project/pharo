"
I am BaselineOfSton, I load STON (Smalltalk Object Notation).
I am a BaselineOf.
"
Class {
	#name : 'BaselineOfSton',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSton',
	#package : 'BaselineOfSton'
}

{ #category : 'baselines' }
BaselineOfSton >> baseline: spec [
	<baseline>
	spec
		for: #common
		do: [ spec blessing: #baseline.
			spec
				package: 'STON-Core';
				package: 'STON-Tests' with: [ spec requires: #('STON-Core') ];
				group: 'Core' with: #('STON-Core');
				group: 'Tests' with: #('STON-Tests');
				group: 'default' with: #('STON-Core' 'STON-Tests') ]
]
