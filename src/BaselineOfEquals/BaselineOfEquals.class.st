Class {
	#name : 'BaselineOfEquals',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfEquals',
	#package : 'BaselineOfEquals'
}

{ #category : 'baselines' }
BaselineOfEquals >> baseline: spec [
	<baseline>

	spec for: #'common' do: [
		spec 
			package: #Equals;
			package: #'Equals-Tests' with: [ spec requires: #(Equals) ].
		spec
			group: 'Core' with: #( 'Equals' );
			group: 'Tests' with: #( 'Equals-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]

]
