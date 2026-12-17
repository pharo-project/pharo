"
I run Renraku rules on packages from a shell and print one line per critique: where it is and which rule reports it.

	pharo Pharo.image lint 'MyProject.*' --rules-from 'MyProject.*' --fail-on-critique

PACKAGE and --rules-from take an exact package name or a regex, as the test command does. Without --rules-from every visible rule runs. With --fail-on-critique I exit with code 1 when any rule reports something. ReLintRunner does the work.
"
Class {
	#name : 'ClapLintRunner',
	#superclass : 'ClapPharoApplication',
	#category : 'Renraku-CLI-Core',
	#package : 'Renraku-CLI',
	#tag : 'Core'
}

{ #category : 'command line' }
ClapLintRunner class >> commandSpecification [

	<commandline>
	| spec |
	spec := (ClapCommandSpec id: #lint)
		        commandClass: self;
		        addHelp;
		        description: 'Run Renraku rules on packages and print what they report';
		        addFlagWithPositional: #'rules-from' description: 'run only the rules defined in packages matching this pattern';
		        addFlag: #'fail-on-critique' description: 'if a rule reports anything, exit with error code 1';
		        addPositional: #PACKAGE spec: [ :positional |
				        positional
					        description: 'Lint packages matching this pattern';
					        multiple: true ];
		        yourself.
	self addRenameOptionTo: spec.
	^ spec
]

{ #category : 'private - packages selection' }
ClapLintRunner >> addPackagesMatching: aString to: aSet [

	(self packageOrganizer hasPackage: aString) ifTrue: [ ^ aSet add: aString ].
	self packageOrganizer packageNames select: [ :each | aString asRegex matches: each ] thenDo: [ :each | aSet add: each ]
]

{ #category : 'private - printing' }
ClapLintRunner >> describe: aCritique [
	"Where aCritique is, then the rule reporting it: Package Class>>selector:line: rule for a node, the entity otherwise"

	| anchor |
	anchor := aCritique sourceAnchor.
	^ anchor providesInterval
		  ifTrue: [ self describe: aCritique inMethod: anchor entity methodNode compiledMethod ]
		  ifFalse: [
				  '{1}: {2}' format: {
						  anchor entity printString.
						  aCritique title } ]
]

{ #category : 'private - printing' }
ClapLintRunner >> describe: aCritique inMethod: aMethod [

	| line |
	line := aMethod sourceCode lineNumberCorrespondingToIndex: aCritique sourceAnchor interval first.
	^ '{1} {2}:{3}: {4}' format: {
			  aMethod package name.
			  aMethod name.
			  line.
			  aCritique title }
]

{ #category : 'execution' }
ClapLintRunner >> execute [

	| critiques |
	self prepareImageAndExit.
	critiques := self runner critiques.
	critiques do: [ :each | self inform: (self describe: each) ].
	self inform: critiques size printString , ' critiques.'.
	(critiques isNotEmpty and: [ self hasFlag: #'fail-on-critique' ]) ifTrue: [ ^ self exitFailure: 'Lint rules report critiques' ]
]

{ #category : 'private - packages selection' }
ClapLintRunner >> packagesMatchingAll: patterns [
	"The packages named by patterns, each an exact package name or a regex, as the test command reads them"

	| names |
	names := Set new.
	patterns do: [ :each | self addPackagesMatching: each to: names ].
	^ names asArray collect: [ :each | self packageOrganizer packageNamed: each ]
]

{ #category : 'accessing' }
ClapLintRunner >> runner [

	| packages |
	packages := self packagesMatchingAll: ((self positional: #PACKAGE ifAbsent: [ #(  ) ]) collect: [ :each | each value ]).
	^ (self hasFlag: #'rules-from')
		  ifTrue: [
				  ReLintRunner
					  packages: packages
					  rules: (ReLintRunner rulesDefinedIn: (self packagesMatchingAll: { (self positional: #'rules-from') value })) ]
		  ifFalse: [ ReLintRunner packages: packages ]
]
