Class {
	#name : 'BaselineOfUnifiedFFI',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfUnifiedFFI',
	#package : 'BaselineOfUnifiedFFI'
}

{ #category : 'baselines' }
BaselineOfUnifiedFFI >> baseline: spec [

	<baseline>
	| repository |
	repository := self packageRepositoryURLForSpec: spec.
	spec for: #common do: [
			spec postLoadDoIt: #reset.

			"UnifiedFFI extends Bitmap with tfPointerAddress"
			spec baseline: 'Display' with: [ spec loads: #( 'Core' ) from: repository ].

			"The tests decompile FFI methods"
			spec baseline: 'Flashback' with: [ spec loads: #( 'Core' ) from: repository ].

			spec baseline: 'OSEnvironments' with: [ spec loads: #( 'Core' ) from: repository ].
			spec baseline: 'OSEnvironmentsTests' with: [
				spec
					repository: repository;
					className: 'BaselineOfOSEnvironments';
					loads: #( 'Tests' ) ].

			spec
				package: 'UnifiedFFI' with: [ spec requires: #( 'Display' ) ];
				package: 'UnifiedFFI-Tests' with: [ spec requires: #( 'UnifiedFFI' 'OSEnvironments' 'Flashback' ) ].

			spec
				group: 'default' with: #( 'core' );
				group: 'minimal' with: #( 'UnifiedFFI' 'OSEnvironments' );
				group: 'core' with: #( 'minimal' 'Tests' );
				group: 'Tests' with: #( 'UnifiedFFI-Tests' 'OSEnvironmentsTests' ) ]
]

{ #category : 'do-its' }
BaselineOfUnifiedFFI >> reset [

	self classNamed: #FFIMethodRegistry ifPresent: [ :class | class resetAll ].

	self classNamed: #FFIBackend ifPresent: [ :class | class reset ]
]
