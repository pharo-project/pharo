Class {
	#name : 'BaselineOfNewValueHolder',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfNewValueHolder',
	#package : 'BaselineOfNewValueHolder'
}

{ #category : 'baselines' }
BaselineOfNewValueHolder >> baseline: spec [
	<baseline>
	
	spec for: #common do: [ 
		"NewValueHolder is a Model"
		spec baseline: 'MorphicCore' with: [ spec loads: #( 'System-Model' ) ].
		spec package: 'NewValueHolder-Core' with: [ spec requires: #( 'MorphicCore' ) ].
		spec package: 'NewValueHolder-Tests' 
			with: [ spec requires: #('NewValueHolder-Core') ].
		
		spec group: 'default' with: #('core' 'Tests').
		spec group: 'core' with: #('NewValueHolder-Core').
		spec group: 'Tests' with: #('NewValueHolder-Tests') ]
]

{ #category : 'accessing' }
BaselineOfNewValueHolder >> project [
	
	| aProject |
	
	aProject := super project.
	aProject loadType: #atomic.
	^ aProject
]
