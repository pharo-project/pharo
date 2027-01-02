"
I am the baseline for loading Traits in a bootstraped image.
Usually  my core is loaded during the bootstrap process by Hermes. 
The other parts are loaded after using Metacello.

However  I have the following groups to describe the dependencies:

- core : is the minimal core implementation of Traits. Loaded by Hermes
- compatibility: I include a compatibility package with the old traits and classes to be used only to accept the extension methods. This will be removed with the time.
- core-traits: Minimum required to use in an image.
- default: I include the tests and all the previous.
- Tests: the tests of Traits.
"
Class {
	#name : 'BaselineOfTraits',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfTraits',
	#package : 'BaselineOfTraits'
}

{ #category : 'baselines' }
BaselineOfTraits class >> corePackageNames [

	^ self packagesOfGroupNamed: 'Core'
]

{ #category : 'baselines' }
BaselineOfTraits class >> coreTraitsPackageNames [

	^ self packagesOfGroupNamed: 'core-traits'
]

{ #category : 'baselines' }
BaselineOfTraits >> baseline: spec [

	<baseline>
	spec for: #common do: [
			spec
				baseline: 'Reflectivity';
				baseline: 'Slot' with: [ spec loads: #( 'Core' 'Slot-Examples' ) ].

			spec
				package: 'Traits';
				package: 'Kernel-Traits';
				package: 'Kernel-Traits-Tests' with: [ spec requires: #( 'Kernel-Traits' ) ];
				package: 'Traits-Tests' with: [ spec requires: #( 'Traits' 'Kernel-Traits' 'Reflectivity' 'Slot' ) ].

			spec group: 'Core' with: #( 'Traits' ).

			spec group: 'core-traits' with: #( 'Kernel-Traits' ).

			spec group: 'default' with: #( 'core-traits' ).
			spec group: 'Tests' with: #( 'default' 'Kernel-Traits-Tests' 'Traits-Tests' ) ]
]
