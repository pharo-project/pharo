Class {
	#name : 'BaselineOfTestRunner',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfTestRunner',
	#package : 'BaselineOfTestRunner'
}

{ #category : 'baselines' }
BaselineOfTestRunner >> baseline: spec [
	<baseline>
	spec
		for: #common
		do: [ 
			"NewTestRunnerTest runs examples of SUnit-Tests"
			spec baseline: 'SUnitTests' with: [
				spec
					className: 'BaselineOfSUnit';
					loads: 'Tests' ].
			spec
				package: 'TestRunner-Core';
				package: 'TestRunner-FakeTests';
				package: 'TestRunner-Tests' with: [ spec requires: #('TestRunner-Core' 'TestRunner-FakeTests' 'SUnitTests') ] ].
			
			spec
				group: 'Core' with: #( 'TestRunner-Core' );
				group: 'Tests' with: #( 'TestRunner-Tests' 'TestRunner-FakeTests' );
				group: 'default' with: #( 'Core' 'Tests' );
				group: 'All' with: #( 'Core' 'Tests' )
]
