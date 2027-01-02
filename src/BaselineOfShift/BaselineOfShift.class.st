Class {
	#name : 'BaselineOfShift',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfShift',
	#package : 'BaselineOfShift'
}

{ #category : 'baselines' }
BaselineOfShift >> baseline: spec [
	<baseline>
	spec
		for: #pharo
		do:
			[
			"The tests use the kinds of slots and class variables of VariablesLibrary"
			spec baseline: 'Slot' with: [ spec loads: 'Core' ].
			spec package: 'Shift-ClassBuilder'.
			spec package: 'Shift-ClassBuilder-Tests' with:[spec requires: #('Core' 'Slot')].

			spec
				group: 'Core' with: #('Shift-ClassBuilder');
				group: 'dev' with: #('Core' 'tests');
				group: 'shift-tests' with: #('Shift-ClassBuilder-Tests');
				group: 'Tests' with: #('shift-tests');
				group: 'default' with: #('Core')
			]
]
