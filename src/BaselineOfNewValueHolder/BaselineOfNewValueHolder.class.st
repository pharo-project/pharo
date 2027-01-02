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
		
		spec group: 'default' with: #('Core' 'Tests').
		spec group: 'Core' with: #('NewValueHolder-Core').
		"Old name of Core. Spec uses it: remove it once Spec uses Core"
		spec group: 'core' with: #('Core').
		spec group: 'Tests' with: #('NewValueHolder-Tests') ]
]

{ #category : 'accessing' }
BaselineOfNewValueHolder >> project [
	
	| aProject |
	
	aProject := super project.
	aProject loadType: #atomic.
	^ aProject
]
