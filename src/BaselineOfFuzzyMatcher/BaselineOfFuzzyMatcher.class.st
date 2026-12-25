Class {
	#name : 'BaselineOfFuzzyMatcher',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfFuzzyMatcher',
	#package : 'BaselineOfFuzzyMatcher'
}

{ #category : 'baselines' }
BaselineOfFuzzyMatcher >> baseline: spec [
	<baseline>
	spec for: #'common' do: [
		spec
			package: 'FuzzyMatcher';
			package: 'FuzzyMatcher-Examples' with: [ spec requires: #( 'FuzzyMatcher' ) ];
			package: 'FuzzyMatcher-Tests' with: [ spec requires: #( 'FuzzyMatcher' ) ].

		spec
			group: 'Core' with: #( 'FuzzyMatcher' );
			group: 'Examples' with: #( 'FuzzyMatcher-Examples' );
			group: 'Tests' with: #( 'FuzzyMatcher-Tests' );
			group: 'default' with: #( 'Core' 'Examples' 'Tests' ) ]
]
