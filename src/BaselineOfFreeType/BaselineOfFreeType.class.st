Class {
	#name : 'BaselineOfFreeType',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfFreeType',
	#package : 'BaselineOfFreeType'
}

{ #category : 'accessing' }
BaselineOfFreeType class >> uiPackageNames [

	^ self packagesOfGroupNamed: #ui
]

{ #category : 'baselines' }
BaselineOfFreeType >> baseline: spec [

	<baseline>
	spec for: #common do: [
			spec
				baseline: 'UnifiedFFI' with: [ spec loads: #minimal ];
				baseline: 'Display' with: [ spec loads: #Core ];
				baseline: 'Fonts' with: [ spec loads: #Core ];
				baseline: 'ZincCharacterEncoding' with: [ spec loads: #Core ];
				baseline: 'MorphicWidgets'.

			spec
				package: 'FreeType' with: [ spec requires: #( 'UnifiedFFI' 'Display' 'Fonts' ) ];
				package: 'FreeType-Graphics' with: [ spec requires: #( 'FreeType' 'ZincCharacterEncoding' ) ];
				package: 'EmbeddedFreeType' with: [ spec requires: #( 'FreeType' 'ZincCharacterEncoding' ) ];
				package: 'EmbeddedFreeType-Tests' with: [ spec requires: #( 'EmbeddedFreeType' ) ];
				package: 'FreeType-Tests' with: [ spec requires: #( 'FreeType-Graphics' 'EmbeddedFreeType' 'MorphicWidgets' ) ].

			"FreeTypeFont renders its glyphs with FreeType-Graphics, so the core needs it"
			spec
				group: 'Core' with: #( 'FreeType' 'EmbeddedFreeType' 'FreeType-Graphics' );
				group: 'ui' with: #( 'Core' );
				group: 'Tests' with: #( 'Core' 'FreeType-Tests' 'EmbeddedFreeType-Tests' ) ]
]

{ #category : 'accessing' }
BaselineOfFreeType >> project [
	
	| aProject |
	
	aProject := super project.
	aProject loadType: #atomic.
	^ aProject
]
