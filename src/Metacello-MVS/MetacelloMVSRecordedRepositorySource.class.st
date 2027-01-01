"
I am a repository source that answers from versions and baselines given up front: replayed from what another source answered (see MetacelloMVSRecordingRepositorySource), or written by hand in tests (repository:version:project:baseline:). I keep versions, dates, failures to read versions, the definitions of each baseline, and the problems of reading them. storeOn: writes me as Smalltalk code, to keep as a fixture.

problems: for each baseline (where it was read from -> its class), the problems of reading it, as the fixture writes them: #( kind severity text ). They have no request: the request is the one of whoever reads me, and baselineOf:in:at:into: makes them findings of its report.
unreadable: for each place with no baseline to read, the problems that say why, in the same form.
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
		'versionNames',
		'problems'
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
MetacelloMVSRecordedRepositorySource >> baselineOf: aProjectName in: aRepository at: aVersion into: aReport ifFound: aBlock [
	"What the baseline was when it was recorded, where it is read from (aRepository at aVersion, or the description of a dev version), its problems given to aReport; or what made its repository unreadable there; or that it was not recorded"

	| description key |
	description := aVersion descriptionIn: aRepository.
	key := description -> ('BaselineOf' , aProjectName).
	baselines at: key ifPresent: [ :definitions |
		self report: (problems at: key) to: aReport.
		^ aBlock value: definitions ].
	self
		report: (unreadable at: description ifAbsent: [
			 { { #repositoryFailure. #error. 'Not recorded: the baseline of ' , aRepository , ' ' , aVersion printString } } ])
		to: aReport
]

{ #category : 'initialization' }
MetacelloMVSRecordedRepositorySource >> initialize [

	super initialize.
	versionNames := Dictionary new.
	versionFailures := Dictionary new.
	dates := Dictionary new.
	baselines := Dictionary new.
	problems := Dictionary new.
	unreadable := Dictionary new.
	redirects := Dictionary new
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> problemsOf: aCollectionOfFindings [
	"The findings a recording got, as the fixture writes them. Their request is the recording's: only kind, severity and text are kept"

	^ (aCollectionOfFindings collect: [ :each |
		   {
			   each kind.
			   each severity.
			   each text } ]) asArray
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> readFrom: aRepositoryDescription baseline: aBaselineDefinitions [
	"A baseline read from aRepositoryDescription with no problem (see readFrom:baseline:problems:)"

	self readFrom: aRepositoryDescription baseline: aBaselineDefinitions problems: #(  )
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> readFrom: aRepositoryDescription baseline: aBaselineDefinitions findings: aCollectionOfFindings [
	"A baseline a recording read, with the findings of reading it (see problemsOf:)"

	self readFrom: aRepositoryDescription baseline: aBaselineDefinitions problems: (self problemsOf: aCollectionOfFindings)
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> readFrom: aRepositoryDescription baseline: aBaselineDefinitions problems: aCollectionOfProblems [
	"A baseline read from aRepositoryDescription (a repository at a version or ref), with the problems of reading it as #( kind severity text ), kept by where it was read from and by its class: one repository can hold the baselines of several projects"

	| key |
	key := aRepositoryDescription -> (aBaselineDefinitions definitions detect: [ :each | each isClassDefinition ]) className asString.
	baselines at: key put: aBaselineDefinitions.
	problems at: key put: aCollectionOfProblems asArray
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> readFrom: aRepositoryDescription unreadableFindings: aCollectionOfFindings [
	"A recording found no baseline to read at aRepositoryDescription, for the findings aCollectionOfFindings"

	unreadable at: aRepositoryDescription put: (self problemsOf: aCollectionOfFindings)
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> recordings [

	^ {
		  versionNames.
		  versionFailures.
		  dates.
		  baselines.
		  problems.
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

{ #category : 'reading' }
MetacelloMVSRecordedRepositorySource >> report: aCollectionOfProblems to: aReport [
	"Each problem is #( kind severity text ), as the fixture writes it"

	aCollectionOfProblems do: [ :each | aReport severity: each second kind: each first text: each third ]
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository at: aVersion baseline: aBaselineDefinitions [
	"A baseline read from aRepository at aVersion (see readFrom:baseline:)"

	self readFrom: aRepository , ':' , aVersion baseline: aBaselineDefinitions
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository at: aVersion class: aClassTuple methods: aCollectionOfMethodTuples readFrom: aRepositoryDescription problems: aCollectionOfTriples [
	"The baseline of aRepository at aVersion: its class as (name, superclass name, instance variables, class variables, class instance variables), its methods as (meta, protocol, source), where it was read from, and the problems of reading it as (kind, severity, text)"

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
	self
		readFrom: aRepository , ':' , aVersion
		baseline: (MetacelloBaselineDefinitions definitions: definitions repository: aRepositoryDescription)
		problems: aCollectionOfTriples
]

{ #category : 'building' }
MetacelloMVSRecordedRepositorySource >> repository: aRepository at: aVersion unreadable: aCollectionOfTriples [
	"aRepository at aVersion had no baseline to read, for the problems aCollectionOfTriples"

	unreadable at: aRepository , ':' , aVersion put: aCollectionOfTriples asArray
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

{ #category : 'reading' }
MetacelloMVSRecordedRepositorySource >> repositoryHoldsBaselineOf: aProjectSpec ifFail: aBlock [
	"Whether the baseline of aProjectSpec was recorded where it names. aBlock is given why when the recording could not read there"

	| description |
	description := aProjectSpec repositoryDescriptions first.
	(baselines includesKey: description -> aProjectSpec className asString) ifTrue: [ ^ true ].
	(unreadable at: description ifAbsent: [ #(  ) ])
		detect: [ :each | each first = #repositoryFailure ]
		ifFound: [ :each | ^ aBlock value: each third ].
	^ false
]

{ #category : 'printing' }
MetacelloMVSRecordedRepositorySource >> storeBaseline: aBaselineDefinitions problems: aCollectionOfProblems of: aRepository at: aVersion on: aStream [
	"The baseline class and its own methods: the other classes of the baseline package are not read (see MetacelloBaselineSandbox>>baselineClass)"

	| class |
	class := aBaselineDefinitions definitions detect: [ :each | each isClassDefinition ].
	aStream
		newLine;
		tab;
		nextPutAll: 'repository: ';
		print: aRepository;
		nextPutAll: ' at: ';
		print: aVersion;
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
		print: aCollectionOfProblems;
		nextPut: $;
]

{ #category : 'printing' }
MetacelloMVSRecordedRepositorySource >> storeOn: aStream [
	"Smalltalk code that builds this source again, to keep as a fixture"

	aStream nextPutAll: '(MetacelloMVSRecordedRepositorySource new'.
	(versionNames keys sort: [ :a :b | a <= b ]) do: [ :repository |
		aStream
			newLine;
			tab;
			nextPutAll: 'repository: ';
			print: repository;
			nextPutAll: ' versions: ';
			print: ((versionNames at: repository) sort: [ :a :b | a <= b ]);
			nextPut: $;.
		(dates at: repository ifAbsent: [ nil ]) ifNotNil: [ :each |
			aStream
				newLine;
				tab;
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
			newLine;
			tab;
			nextPutAll: 'repository: ';
			print: repository;
			nextPutAll: ' failsWith: ';
			print: (versionFailures at: repository);
			nextPut: $; ].
	(redirects keys sort: [ :a :b | a <= b ]) do: [ :written |
		aStream
			newLine;
			tab;
			nextPutAll: 'redirect: ';
			print: written;
			nextPutAll: ' to: ';
			print: (redirects at: written);
			nextPut: $; ].
	"Baselines are kept by where they are read from, repository:version, and by class"
	(baselines keys sort: [ :a :b | a printString <= b printString ]) do: [ :key |
		self
			storeBaseline: (baselines at: key)
			problems: (problems at: key)
			of: (key key copyUpToLast: $:)
			at: (key key copyAfterLast: $:)
			on: aStream ].
	(unreadable keys sort: [ :a :b | a <= b ]) do: [ :key |
		self
			storeUnreadable: (unreadable at: key)
			of: (key copyUpToLast: $:)
			at: (key copyAfterLast: $:)
			on: aStream ].
	aStream
		newLine;
		tab;
		nextPutAll: 'yourself)'
]

{ #category : 'printing' }
MetacelloMVSRecordedRepositorySource >> storeUnreadable: aCollectionOfProblems of: aRepository at: aVersion on: aStream [

	aStream
		newLine;
		tab;
		nextPutAll: 'repository: ';
		print: aRepository;
		nextPutAll: ' at: ';
		print: aVersion;
		nextPutAll: ' unreadable: ';
		print: aCollectionOfProblems;
		nextPut: $;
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
