Class {
	#name : 'MetacelloMVSBaselineSandboxTest',
	#superclass : 'MetacelloTestCase',
	#category : 'Metacello-MVS-Tests',
	#package : 'Metacello-MVS-Tests'
}

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> baselineMethod: bodyLines [

	^ String lf join:
		  { ''. '{ #category : ''baselines'' }'. 'BaselineOfFoo >> baseline: spec ['. '<baseline>' } , bodyLines , { ']' }
]

{ #category : 'running' }
MetacelloMVSBaselineSandboxTest >> descriptionOf: aProjectSpec [

	^ aProjectSpec repositoryDescriptions first
]

{ #category : 'running' }
MetacelloMVSBaselineSandboxTest >> fooSandbox [

	^ self sandboxOnTonel: (self tonelOf: { (self baselineMethod: #( 'spec for: #common do: [ spec package: ''Foo'' ]' )) })
]

{ #category : 'running' }
MetacelloMVSBaselineSandboxTest >> fooSandboxWithRepository [

	^ self
		  sandboxOnTonel: (self tonelOf: { (self baselineMethod: #( 'spec for: #common do: [ spec package: ''Foo'' ]' )) })
		  repository: 'github://o/foo:v1.0.0/src'
]

{ #category : 'running' }
MetacelloMVSBaselineSandboxTest >> projectOf: aProjectSpec [
	"The project a spec read from a baseline names: its baseline's"

	^ aProjectSpec className allButFirst: 'BaselineOf' size
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> requirementsOf: bodyLines [

	^ (self sandboxOnTonel: (self tonelOf: { (self baselineMethod: bodyLines) })) requirementsInto: MetacelloMVSProjectVersion new
]

{ #category : 'running' }
MetacelloMVSBaselineSandboxTest >> sandboxOnTonel: aString [
	"A sandbox on the BaselineOf class of the Tonel file aString"

	^ MetacelloBaselineSandbox onDefinitions: (TonelParser parseString: aString)
]

{ #category : 'running' }
MetacelloMVSBaselineSandboxTest >> sandboxOnTonel: aString repository: aRepositoryString [

	^ MetacelloBaselineSandbox onDefinitions: (TonelParser parseString: aString) repository: aRepositoryString
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testABaselineOfTheSameRepositoryStaysAtTheReadVersion [
	"Like Spec2 declaring SpecCore with the repository it is loaded from"

	| tonel requirements |
	tonel := self tonelOf: { (self baselineMethod:
			          #( 'spec for: #common do: [ spec baseline: ''Core'' with: [ spec repository: ((self packageRepositoryURLForSpec: spec) ifEmpty: [ ''github://o/foo:main/src'' ]) ] ]' )) }.
	requirements := (self sandboxOnTonel: tonel repository: 'github://o/foo:v2.0.6/src') requirementsInto: MetacelloMVSProjectVersion new.
	self assert: (self descriptionOf: requirements first) equals: 'github://o/foo:v2.0.6/src'
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testABaselineOverridingPackageRepositoryURLCanCallSuper [
	"Like Famix: packageRepositoryURL ^ super packageRepositoryURL ifEmpty: [ ... ]"

	| tonel requirements |
	tonel := self tonelOf: {
			         (self baselineMethod:
				          #( 'spec for: #common do: [ spec baseline: ''Core'' with: [ spec repository: self packageRepositoryURL ] ]' )).
			         (String lf join:
				          #( '' '{ #category : ''accessing'' }' 'BaselineOfFoo >> packageRepositoryURL ['
				             '^ super packageRepositoryURL ifEmpty: [ ''tonel://elsewhere'' ]'
				             ']' )) }.
	requirements := (self sandboxOnTonel: tonel repository: 'github://o/foo:v2.0.6/src') requirementsInto: MetacelloMVSProjectVersion new.
	self assert: (self descriptionOf: requirements first) equals: 'github://o/foo:v2.0.6/src'
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testAGroupRequiresWhatItReaches [

	| projectVersion |
	projectVersion := MetacelloMVSProjectVersion new.
	(self sandboxOnTonel: (self tonelOf: { (self baselineMethod:
				   #( 'spec for: #common do: [' 'spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ].'
				      'spec baseline: ''Tester'' with: [ spec repository: ''github://o/tester:v1.0.0/src'' ].'
				      'spec package: ''Foo-Core'' with: [ spec requires: #(''Bar'') ].'
				      'spec package: ''Foo-Tests'' with: [ spec requires: #(''Foo-Core'' ''Tester'') ].'
				      'spec group: ''default'' with: #(''Foo-Core'').' 'spec group: ''Tests'' with: #(''Foo-Tests'') ]' )) }))
		requirementsInto: projectVersion.

	self
		assertCollection: ((projectVersion referencesFor: #( 'Tests' ) into: projectVersion) collect: [ :each | self projectOf: each ])
		hasSameElements: #( 'Bar' 'Tester' ).
	self assert: ((projectVersion referencesFor: #(  ) into: projectVersion) collect: [ :each | self projectOf: each ]) asArray equals: #( 'Bar' )
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testAGroupTheBaselineDoesNotDeclareIsAnError [

	| projectVersion found |
	projectVersion := MetacelloMVSProjectVersion new.
	(self sandboxOnTonel: (self tonelOf: { (self baselineMethod: #( 'spec for: #common do: [ spec package: ''Foo-Core'' ]' )) }))
		requirementsInto: projectVersion.
	found := MetacelloMVSProjectVersion new
		         request: MetacelloUserRequest new;
		         yourself.

	self assert: (projectVersion referencesFor: #( 'Missing' ) into: found) isEmpty.
	self assert: (found findings anySatisfy: [ :each |
			 (each kind = #missingGroup) and: [ each isError and: [ each text includesSubstring: 'Missing' ] ] ]).
	self assert: projectVersion findings isEmpty
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testAPlainBaselineAsksTheImageNothing [

	| sandbox |
	sandbox := self sandboxOnTonel: (self tonelOf: { (self baselineMethod:
				             #( 'spec for: #common do: [ spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ] ]' )) }).
	self
		assert: sandbox imageQueries isEmpty;
		deny: sandbox usesRemovedMetacelloAPI
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testAnAliasKeepsItsNameAndWhatItLoads [
	"Like XMLParser: BitmapCharacterSet, and its alias BitmapCharacterSet Tests loading Tests; both the same project, each kept with how it was declared"

	| requirements |
	requirements := self requirementsOf:
		                #( 'spec for: #common do: [' 'spec baseline: ''Bar'' with: [ spec loads: #(''Core''); repository: ''github://o/bar:v1.2.0/src'' ].'
		                   'spec project: ''Bar Tests'' copyFrom: ''Bar'' with: [ spec loads: #(''Tests'') ].'
		                   'spec package: ''Foo-Core'' with: [ spec requires: #(''Bar'' ''Bar Tests'') ] ]' ).
	self
		assert: (requirements collect: [ :each | self projectOf: each ]) asArray equals: #( 'Bar' 'Bar' );
		assert: (requirements collect: [ :each | each name ]) asSet equals: #( 'Bar' 'Bar Tests' ) asSet;
		assert: (requirements collect: [ :each | each loads ]) asSet
		equals: { #( 'Core' ). #( 'Tests' ) } asSet
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testAnnouncesNothing [
	"Compiling the anonymous baseline class must not announce its methods to the system: Epicea and the tools would record them as changes of a class of that name"

	| sandbox announcements |
	sandbox := self fooSandbox.
	announcements := OrderedCollection new.
	SystemAnnouncer uniqueInstance
		when: MethodAdded , ProtocolAdded
		do: [ :announcement | announcements add: announcement ]
		for: self.
	[ sandbox baselineClass ] ensure: [ SystemAnnouncer uniqueInstance unsubscribe: self ].
	self assertEmpty: announcements
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testAnnouncesNothingWhenItKnowsTheRepository [
	"The superclass answering where the baseline is read from is installed nowhere either"

	| sandbox announcements |
	sandbox := self fooSandboxWithRepository.
	announcements := OrderedCollection new.
	SystemAnnouncer uniqueInstance
		when: MethodAdded , ProtocolAdded
		do: [ :announcement | announcements add: announcement ]
		for: self.
	[ sandbox baselineClass ] ensure: [ SystemAnnouncer uniqueInstance unsubscribe: self ].
	self assertEmpty: announcements
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testFindsTheRemovedMetacelloAPI [

	| sandbox |
	sandbox := self sandboxOnTonel: (self tonelOf: { (self baselineMethod:
				             #( 'spec for: #common do: [ spec baseline: ''Core'' with: [ spec repository: self packageRepositoryURL ] ]' )) }).
	self assert: sandbox usesRemovedMetacelloAPI
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testFindsWhatTheBaselineAsksTheImage [
	"Like OrderPreservingDictionary checking Smalltalk globals, NewTools asking BaselineOfPharo"

	| tonel sandbox |
	tonel := self tonelOf: {
			         (self baselineMethod:
				          #( '"Smalltalk in a comment does not count"' 'spec for: #common do: [ spec baseline: ''Bar'' with: [ spec repository: (self classNamed: #BaselineOfPharo) barRepository ] ]' )).
			         (String lf join:
				          #( '' '{ #category : ''accessing'' }' 'BaselineOfFoo >> customProjectAttributes ['
				             '^ (Smalltalk globals includesKey: #GTInspector) ifTrue: [ #( #gt ) ] ifFalse: [ #() ]'
				             ']' )) }.
	sandbox := self sandboxOnTonel: tonel.
	self assert: sandbox imageQueries equals: #( 'Smalltalk' 'classNamed:' )
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testHelperMethodsOfTheBaselineAreCompiledToo [

	| tonel requirements |
	tonel := self tonelOf: {
			         (self baselineMethod: #( 'spec for: #common do: [ self declareBarOn: spec ]' )).
			         (String lf join:
				          #( '' '{ #category : ''baselines'' }' 'BaselineOfFoo >> declareBarOn: spec ['
				             'spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ]'
				             ']' )) }.
	requirements := (self sandboxOnTonel: tonel) requirementsInto: MetacelloMVSProjectVersion new.
	self assert: (requirements collect: [ :each | self projectOf: each ]) asArray equals: #( 'Bar' )
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testInstallsNothing [

	self requirementsOf:
		#( 'spec for: #common do: [ spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ] ]' ).
	self deny: (Smalltalk globals includesKey: #BaselineOfFoo)
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testLeavesAClassOfTheSameNameUntouched [
	"BaselineOfTestToLock2 is in the image: reading another baseline of that name must neither change it nor use it"

	| superclassBefore sourceBefore sandboxClass |
	superclassBefore := BaselineOfTestToLock2 superclass.
	sourceBefore := (BaselineOfTestToLock2 >> #baseline:) sourceCode.
	sandboxClass := (MetacelloBaselineSandbox
		                 onDefinitions: (MetacelloBaselineDefinitions
				                  baselineClassNamed: 'BaselineOfTestToLock2'
				                  method: 'baseline: spec
	<baseline>
	spec for: #common do: [ spec package: ''Other'' ]'
				                  repository: 'github://o/lock2:v1.0.0') definitions
		                 repository: 'github://o/lock2:v1.0.0') baselineClass.

	self deny: sandboxClass identicalTo: BaselineOfTestToLock2.
	self assert: BaselineOfTestToLock2 superclass identicalTo: superclassBefore.
	self assert: (BaselineOfTestToLock2 >> #baseline:) sourceCode equals: sourceBefore.
	self assert: sandboxClass version spec packageNames asArray equals: #( 'Other' )
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testLeavesTheChangesFileUntouched [
	"The anonymous baseline class is installed nowhere: compiling its methods must not log them in the changes file"

	| sandbox before |
	sandbox := self fooSandbox.
	before := SourceFiles changesFileStream size.
	sandbox baselineClass.
	self assert: SourceFiles changesFileStream size equals: before
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testLeavesTheChangesFileUntouchedWhenItKnowsTheRepository [
	"The superclass answering where the baseline is read from is installed nowhere either"

	| sandbox before |
	sandbox := self fooSandboxWithRepository.
	before := SourceFiles changesFileStream size.
	sandbox baselineClass.
	self assert: SourceFiles changesFileStream size equals: before
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testLeavesTheExtensionsOfTheBaselinePackageOut [
	"A baseline package may extend other classes (BaselineOfAlexandrie extends SDL_Version with versionString): the sandbox compiles only the methods of the baseline class, so it neither gets the extension nor puts it in a package of the image"
	| extension sandboxClass |
	extension := MCMethodDefinition
		             className: 'Object'
		             classIsMeta: false
		             selector: #metacelloSandboxExtension
		             category: '*BaselineOfFoo'
		             timeStamp: ''
		             source: 'metacelloSandboxExtension ^ 1'.
	sandboxClass := (MetacelloBaselineSandbox onDefinitions:
		                 (TonelParser parseString: (self tonelOf: { (self baselineMethod: #( 'spec for: #common do: [ spec package: ''Foo'' ]' )) })) , { extension })
		                baselineClass.
	self deny: (sandboxClass includesSelector: #metacelloSandboxExtension).
	self deny: (Object includesSelector: #metacelloSandboxExtension).
	self deny: (PackageOrganizer default hasPackage: 'BaselineOfFoo')
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testOnlyTheBlocksOfThisPlatformCount [

	| requirements |
	requirements := self requirementsOf:
		                #( 'spec for: #common do: [ spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ] ].'
		                   'spec for: #gemstone do: [ spec baseline: ''Gem'' with: [ spec repository: ''github://o/gem:v1.0.0/src'' ] ].'
		                   'spec for: #pharo do: [ spec baseline: ''Ph'' with: [ spec repository: ''github://o/ph:v1.0.0/src'' ] ]' ).
	self assert: (requirements collect: [ :each | self projectOf: each ]) asSet equals: #( 'Bar' 'Ph' ) asSet
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testProjectsOnlyATestsGroupNeedsAreNotRequired [

	| requirements |
	requirements := self requirementsOf:
		                #( 'spec for: #common do: [' 'spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ].'
		                   'spec baseline: ''Tester'' with: [ spec repository: ''github://o/tester:v1.0.0/src'' ].'
		                   'spec package: ''Foo-Core'' with: [ spec requires: #(''Bar'') ].'
		                   'spec package: ''Foo-Tests'' with: [ spec requires: #(''Foo-Core'' ''Tester'') ].'
		                   'spec group: ''default'' with: #(''Foo-Core'').' 'spec group: ''Tests'' with: #(''Foo-Tests'') ]' ).
	self assert: (requirements collect: [ :each | self projectOf: each ]) asArray equals: #( 'Bar' )
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testReadsTheProjectsABaselineRequires [

	| requirements |
	requirements := self requirementsOf:
		                #( 'spec for: #common do: [' 'spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ].'
		                   'spec baseline: ''Baz'' with: [ spec repository: ''github://o/baz:v2.0.x/src'' ].'
		                   'spec package: ''Foo-Core'' with: [ spec requires: #(''Bar'' ''Baz'') ] ]' ).
	self
		assert: (requirements collect: [ :each | self descriptionOf: each ]) asSet
		equals: #( 'github://o/bar:v1.2.0/src' 'github://o/baz:v2.0.x/src' ) asSet;
		assert: (requirements collect: [ :each | self projectOf: each ]) asSet equals: #( 'Bar' 'Baz' ) asSet
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testSignalsNoDeprecation [
	"Reading a baseline must not use deprecated names: a CI build reads many baselines and would log each use"

	| sandbox |
	sandbox := self fooSandbox.
	self shouldnt: [ sandbox baselineClass ] raise: Deprecation
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testTheClassVariablesOfTheBaselineAreDeclared [

	| tonel requirements |
	tonel := String lf join: {
			         'Class {'.
			         '#name : ''BaselineOfFoo'','.
			         '#superclass : ''BaselineOf'','.
			         '#classVars : [ ''Initialized'' ],'.
			         '#instVars : [ ''loaded'' ],'.
			         '#category : ''BaselineOfFoo'''.
			         '}'.
			         (self baselineMethod:
				          #( 'spec for: #common do: [ spec baseline: ''Bar'' with: [ spec repository: ''github://o/bar:v1.2.0/src'' ] ]' )).
			         ''.
			         '{ #category : ''doits'' }'.
			         'BaselineOfFoo >> postLoad ['.
			         'Initialized := true. loaded := true'.
			         ']' }.
	requirements := (self sandboxOnTonel: tonel) requirementsInto: MetacelloMVSProjectVersion new.
	self assert: requirements size equals: 1
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> testTheOldPackageRepositoryURLAnswersTheReadVersionToo [

	| tonel requirements |
	tonel := self tonelOf: { (self baselineMethod:
			          #( 'spec for: #common do: [ spec baseline: ''Core'' with: [ spec repository: self packageRepositoryURL ] ]' )) }.
	requirements := (self sandboxOnTonel: tonel repository: 'github://o/foo:v2.0.6/src') requirementsInto: MetacelloMVSProjectVersion new.
	self assert: (self descriptionOf: requirements first) equals: 'github://o/foo:v2.0.6/src'
]

{ #category : 'tests' }
MetacelloMVSBaselineSandboxTest >> tonelOf: methodSources [

	^ String lf join: { 'Class {'. '#name : ''BaselineOfFoo'','. '#superclass : ''BaselineOf'','. '#category : ''BaselineOfFoo'''.
		  '}' } , methodSources
]
