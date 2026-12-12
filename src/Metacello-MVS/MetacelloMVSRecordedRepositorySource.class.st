"
I am a repository source that answers from versions and baselines given up front: replayed from what another source answered (see MetacelloMVSRecordingRepositorySource), or written by hand in tests (repository:version:project:baseline:). I keep versions, dates, failures to read versions, and the definitions of each baseline. storeOn: writes me as Smalltalk code, to keep as a fixture.
"
Class {
	#name : 'MetacelloMVSRecordedRepositorySource',
	#superclass : 'MetacelloRepositorySource',
	#instVars : [
		'dates',
		'baselines',
		'versionFailures',
		'redirects',
		'unreadable',
		'versionNames'
	],
	#category : 'Metacello-MVS',
	#package : 'Metacello-MVS'
}

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> addAll: aRecordedSource [
	"Add what aRecordedSource recorded, so that several recordings answer as one"

	self recordings with: aRecordedSource recordings do: [ :mine :theirs | mine addAll: theirs ]
]

{ #category : 'reading' }
MetacelloMVSRecordedRepositorySource >> baselineOf: aProjectName in: aRepository at: aVersion [
	"What the baseline was when it was recorded, where it is read from (aRepository at aVersion, or the description of a dev version); what made its repository unreadable there; or that it was not recorded"

	| description |
	description := aVersion descriptionIn: aRepository.
	^ baselines at: description -> ('BaselineOf' , aProjectName) ifAbsent: [
			  unreadable
				  at: description
				  ifAbsent: [
				  MetacelloBaselineDefinitions error: #repositoryFailure text: 'Not recorded: the baseline of ' , aRepository , ' ' , aVersion printString ] ]
]

{ #category : 'initialization' }
MetacelloMVSRecordedRepositorySource >> initialize [

	super initialize.
	versionNames := Dictionary new.
	versionFailures := Dictionary new.
	dates := Dictionary new.
	baselines := Dictionary new.
	unreadable := Dictionary new.
	redirects := Dictionary new
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> problemsFrom: aCollectionOfTriples into: aBaselineDefinitions [
	"The triples are (kind, severity, text), as #storeBaseline:of:at:on: writes them"

	aCollectionOfTriples do: [ :each |
		aBaselineDefinitions problems add: (MetacelloBaselineProblem severity: each second kind: each first text: each third) ].
	^ aBaselineDefinitions
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> readFrom: aRepositoryDescription baseline: aBaselineDefinitions [
	"A baseline read from aRepositoryDescription (a repository at a version or ref), kept by where it was read from and by its class: one repository can hold the baselines of several projects. One that could not be read (no baseline class known) is kept for where it was read from"

	aBaselineDefinitions hasBaseline
		ifTrue: [
				baselines
					at: aRepositoryDescription -> (aBaselineDefinitions definitions detect: [ :each | each isClassDefinition ]) className asString
					put: aBaselineDefinitions ]
		ifFalse: [ unreadable at: aRepositoryDescription put: aBaselineDefinitions ]
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> recordings [

	^ {
		  versionNames.
		  versionFailures.
		  dates.
		  baselines.
		  unreadable.
		  redirects }
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> redirect: aWrittenDescription to: aDescription [
	"The repository written aWrittenDescription (github://olekscode/SingularizePluralize:v1.0/src) answered as aDescription (github://pharo-contributions/SingularizePluralize:v1.0/src): it was moved"

	redirects at: aWrittenDescription put: aDescription
]

{ #category : 'accessing' }
MetacelloMVSRecordedRepositorySource >> redirects [
	"Written repository description -> the description its repository answered, for the repositories that were moved"

	^ redirects
]

{ #category : 'accessing' }
MetacelloMVSRecordedRepositorySource >> replayPlatform [
	"A platform that makes repositories as the recording saw them: moved ones at their new place"

	^ MetacelloMVSReplayPlatform redirects: redirects
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository at: aVersion baseline: aBaselineDefinitions [
	"A baseline read from aRepository at aVersion (see readFrom:baseline:)"

	self readFrom: aRepository , ':' , aVersion baseline: aBaselineDefinitions
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository at: aVersion class: aClassTuple methods: aCollectionOfMethodTuples readFrom: aRepositoryDescription problems: aCollectionOfTriples [
	"The baseline of aRepository at aVersion: its class as (name, superclass name, instance variables, class variables, class instance variables), its methods as (meta, protocol, source), where it was read from, and the problems of reading it as (violation class name, severity, text)"

	| definitions |
	definitions := OrderedCollection new.
	definitions add: ((MCClassDefinition named: aClassTuple first)
			 superclassName: aClassTuple second;
			 category: aClassTuple first;
			 instVarNames: aClassTuple third;
			 classVarNames: aClassTuple fourth;
			 classInstVarNames: aClassTuple fifth;
			 yourself).
	aCollectionOfMethodTuples do: [ :each |
			definitions add: (MCMethodDefinition
					 className: aClassTuple first
					 classIsMeta: each first
					 selector: (OCParser parseMethod: each third) selector
					 category: each second
					 timeStamp: ''
					 source: each third) ].
	self repository: aRepository at: aVersion baseline: (self
			 problemsFrom: aCollectionOfTriples
			 into: (MetacelloBaselineDefinitions definitions: definitions repository: aRepositoryDescription))
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository at: aVersion unreadable: aCollectionOfTriples [
	"aRepository at aVersion had no baseline to read, for the problems aCollectionOfTriples"

	self
		repository: aRepository
		at: aVersion
		baseline: (self problemsFrom: aCollectionOfTriples into: MetacelloBaselineDefinitions none)
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository dates: aDictionary [

	dates at: aRepository put: aDictionary
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository failsWith: aString [
	"The versions of aRepository could not be read, for the reason aString"

	versionFailures at: aRepository put: aString
]

{ #category : 'recording' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository version: aVersion project: aProjectName baseline: aMethodSource [
	"aVersion of aRepository, whose BaselineOf<aProjectName> has the baseline: method aMethodSource. For tests written by hand"

	versionNames at: aRepository put: ((versionNames at: aRepository ifAbsent: [ #(  ) ]) copyWith: aVersion).
	self repository: aRepository at: aVersion baseline: (MetacelloBaselineDefinitions
		 baselineClassNamed: 'BaselineOf' , aProjectName
		 method: aMethodSource
		 repository: aRepository , ':' , aVersion)
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository versions: aCollection [

	versionNames at: aRepository put: aCollection asArray
]

{ #category : 'printing' }
MetacelloMVSRecordedRepositorySource >> storeBaseline: aBaselineDefinitions of: aRepository at: aVersion on: aStream [
	"The baseline class and its own methods: the other classes of the baseline package are not read (see MetacelloBaselineSandbox>>baselineClass)"

	| problems class |
	problems := (aBaselineDefinitions problems collect: [ :each |
		             {
			             each kind.
			             each severity.
			             each text } ]) asArray.
	aStream
		crtab;
		nextPutAll: 'repository: ';
		print: aRepository;
		nextPutAll: ' at: ';
		print: aVersion.
	aBaselineDefinitions hasBaseline ifFalse: [
		aStream
			nextPutAll: ' unreadable: ';
			print: problems;
			nextPut: $;.
		^ self ].
	class := aBaselineDefinitions definitions detect: [ :each | each isClassDefinition ].
	aStream
		nextPutAll: ' class: ';
		print: {
			class className asString.
			class superclassName asString.
			class instVarNames asArray.
			class classVarNames asArray.
			class classInstVarNames asArray };
		nextPutAll: ' methods: ';
		print:
			((aBaselineDefinitions definitions select: [ :each | each isMethodDefinition and: [ each className = class className ] ])
				 collect: [ :each |
					 {
						 each classIsMeta.
						 each category asString.
						 each source asString } ]) asArray;
		nextPutAll: ' readFrom: ';
		print: aBaselineDefinitions repositoryDescription;
		nextPutAll: ' problems: ';
		print: problems;
		nextPut: $;
]

{ #category : 'printing' }
MetacelloMVSRecordedRepositorySource >> storeOn: aStream [
	"Smalltalk code that builds this source again, to keep as a fixture"

	aStream nextPutAll: '(MetacelloMVSRecordedRepositorySource new'.
	(versionNames keys sort: [ :a :b | a <= b ]) do: [ :repository |
		aStream
			crtab;
			nextPutAll: 'repository: ';
			print: repository;
			nextPutAll: ' versions: ';
			print: ((versionNames at: repository) sort: [ :a :b | a <= b ]);
			nextPut: $;.
		(dates at: repository ifAbsent: [ nil ]) ifNotNil: [ :each |
			aStream
				crtab;
				nextPutAll: 'repository: ';
				print: repository;
				nextPutAll: ' dates: {'.
			(each keys sort: [ :a :b | a <= b ]) do: [ :version |
				aStream
					print: version;
					nextPutAll: ' -> (DateAndTime fromString: ';
					print: (each at: version) printString;
					nextPutAll: '). ' ].
			aStream nextPutAll: '} asDictionary;' ] ].
	(versionFailures keys sort: [ :a :b | a <= b ]) do: [ :repository |
		aStream
			crtab;
			nextPutAll: 'repository: ';
			print: repository;
			nextPutAll: ' failsWith: ';
			print: (versionFailures at: repository);
			nextPut: $; ].
	(redirects keys sort: [ :a :b | a <= b ]) do: [ :written |
		aStream
			crtab;
			nextPutAll: 'redirect: ';
			print: written;
			nextPutAll: ' to: ';
			print: (redirects at: written);
			nextPut: $; ].
	"Baselines are kept by where they are read from, repository:version, and by class"
	(baselines keys sort: [ :a :b | a printString <= b printString ]) do: [ :key |
		self
			storeBaseline: (baselines at: key)
			of: (key key copyUpToLast: $:)
			at: (key key copyAfterLast: $:)
			on: aStream ].
	(unreadable keys sort: [ :a :b | a <= b ]) do: [ :key |
		self
			storeBaseline: (unreadable at: key)
			of: (key copyUpToLast: $:)
			at: (key copyAfterLast: $:)
			on: aStream ].
	aStream
		crtab;
		nextPutAll: 'yourself)'
]

{ #category : 'reading' }
MetacelloMVSRecordedRepositorySource >> versionsOf: aRepository ifFail: aBlock [
	"The versions recorded for aRepository"

	| names known |
	versionFailures at: aRepository ifPresent: [ :text | ^ aBlock value: text ].
	names := versionNames at: aRepository ifAbsent: [ ^ aBlock value: 'Not recorded: the versions of ' , aRepository ].
	known := dates at: aRepository ifAbsent: [ Dictionary new ].
	^ names collect: [ :each | MetacelloProjectVersion name: each date: (known at: each ifAbsent: [ nil ]) ]
]
