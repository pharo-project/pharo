"
I run baselines for mvs resolution: I turn the baseline definitions of a candidate into its `MetacelloMVSProjectVersion`, once per repository description and project (see projectVersionOf:baseline:). Project versions given by hand (tests: repository:at:requires:) are kept and used instead. I never talk to repositories or to a source: the `MetacelloMVSResolver` reads the definitions through its source and hands them to me.

I run the definitions in a `MetacelloBaselineSandbox`. I never signal: the baseline is third-party code, so whatever it fails with becomes a finding of the project version.

I also build and read project specs (specFor:project:loads:, descriptionOf:, projectOf:).
"
Class {
	#name : 'MetacelloMVSGraph',
	#superclass : 'Object',
	#instVars : [
		'projectVersions',
		'givenProjectVersions'
	],
	#category : 'Metacello-MVS',
	#package : 'Metacello-MVS'
}

{ #category : 'reading' }
MetacelloMVSGraph >> causeOf: aCompilationError [
	"Why the baseline does not compile, in one line: what the compiler noticed"

	^ ', ' join: (aCompilationError compilationResult ast allNotices collect: [ :each | each messageText ])
]

{ #category : 'reading' }
MetacelloMVSGraph >> checkPlatformOf: aCandidate in: aSandbox into: aProjectVersion [
	"for: #pharoN.x blocks are accepted, with a warning: the requirements then depend on the image"

	aSandbox platformBlocks ifNotEmpty: [ :platforms | aProjectVersion warning: #platformBlock text: (', ' join: platforms) ]
]

{ #category : 'accessing' }
MetacelloMVSGraph >> description: aDescription requires: aCollectionOfProjectSpecs [
	"Given by hand: the baseline read from aDescription, a directory (tonel:///path), requires aCollectionOfProjectSpecs, and says nothing else"

	(self givenProjectVersionOf: aDescription) references: aCollectionOfProjectSpecs
]

{ #category : 'project specs' }
MetacelloMVSGraph >> descriptionOf: aProjectSpec [
	"The one repository description of aProjectSpec, as written (github://owner/name:ref/path)"

	^ aProjectSpec repositoryDescriptions first
]

{ #category : 'accessing' }
MetacelloMVSGraph >> givenProjectVersionOf: aDescription [
	"The project version given by hand for aDescription, a repository at a version or a directory, for whatever project asks it there"

	^ givenProjectVersions at: aDescription ifAbsentPut: [ MetacelloMVSProjectVersion new ]
]

{ #category : 'accessing' }
MetacelloMVSGraph >> givenProjectVersionOf: aRepository at: aVersion [
	"The project version given by hand for aRepository at the version or ref named aVersion, for whatever project asks it there"

	^ self givenProjectVersionOf: aRepository , ':' , aVersion
]

{ #category : 'initialization' }
MetacelloMVSGraph >> initialize [

	super initialize.
	projectVersions := Dictionary new.
	givenProjectVersions := Dictionary new
]

{ #category : 'project specs' }
MetacelloMVSGraph >> projectOf: aProjectSpec [
	"The name of its project: its baseline's (an alias made with project:copyFrom:with: names the same baseline)"
	^ aProjectSpec className allButFirst: 'BaselineOf' size
]

{ #category : 'reading' }
MetacelloMVSGraph >> projectVersionFrom: aBaselineDefinitions of: aCandidate [
	"Run the baseline in the sandbox, as the version of aCandidate. Never signals: the baseline is third-party code, so whatever it fails with becomes a problem saying the cause; the report names the version. A baseline that does not compile says why in one line. The problems are about the request of aCandidate, the first that asked for this version"

	| projectVersion |
	projectVersion := MetacelloMVSProjectVersion new
		           request: aCandidate request;
		           yourself.
	aBaselineDefinitions problems do: [ :each |
			projectVersion add: (MetacelloResolutionFinding
					 severity: each second
					 kind: each first
					 text: each third
					 request: aCandidate request) ].
	aBaselineDefinitions hasBaseline ifFalse: [ ^ projectVersion ].
	[
		[ self read: aBaselineDefinitions of: aCandidate into: projectVersion ]
			on: OCCompilationError
			do: [ :error | projectVersion error: #baselineFailure text: (self causeOf: error) ] ]
		on: Error
		do: [ :error | projectVersion error: #baselineFailure text: error description ].
	^ projectVersion
]

{ #category : 'reading' }
MetacelloMVSGraph >> projectVersionOf: aCandidate for: aResolver [
	"The project of aCandidate at its version, with what its baseline declares: given by hand for its repository at that version, or read once from the baseline definitions aResolver reads for aCandidate. Kept by where it is read from and by project: one repository can hold the baselines of several projects (Spec2 and SpecCore)"

	^ projectVersions at: aCandidate repositoryDescription -> aCandidate project ifAbsentPut: [
		  givenProjectVersions
			  at: aCandidate repositoryDescription
			  ifAbsent: [ self projectVersionFrom: (aResolver baselineOf: aCandidate) of: aCandidate ] ]
]

{ #category : 'reading' }
MetacelloMVSGraph >> read: aBaselineDefinitions of: aCandidate into: aProjectVersion [

	| sandbox |
	sandbox := MetacelloBaselineSandbox
		           onDefinitions: aBaselineDefinitions definitions
		           repository: aBaselineDefinitions repositoryDescription.
	aProjectVersion repositoryDescription: aBaselineDefinitions repositoryDescription.
	self checkPlatformOf: aCandidate in: sandbox into: aProjectVersion.
	self warnAboutBaselineOf: aCandidate in: sandbox into: aProjectVersion.
	aProjectVersion replacements: sandbox replacements.
	aProjectVersion references: (sandbox requirementsInto: aProjectVersion)
]

{ #category : 'accessing' }
MetacelloMVSGraph >> repository: aRepository at: aVersion projectVersion: aProjectVersion [
	"Given by hand: the project version of aRepository at the version or ref named aVersion, for whatever project asks it there"

	givenProjectVersions at: aRepository , ':' , aVersion put: aProjectVersion
]

{ #category : 'accessing' }
MetacelloMVSGraph >> repository: aRepository at: aVersion replaces: aDictionary [
	"Given by hand: the baseline of aRepository at aVersion replaces project name -> repository string"

	(self givenProjectVersionOf: aRepository at: aVersion) replacements: aDictionary
]

{ #category : 'accessing' }
MetacelloMVSGraph >> repository: aRepository at: aVersion requires: aCollectionOfProjectSpecs [
	"Given by hand: the baseline of aRepository at aVersion requires aCollectionOfProjectSpecs, and says nothing else"

	(self givenProjectVersionOf: aRepository at: aVersion) references: aCollectionOfProjectSpecs
]

{ #category : 'project specs' }
MetacelloMVSGraph >> specFor: aRepositoryString project: aProjectName loads: aCollectionOfNames [
	"A project spec asking aRepositoryString (repository, version, path) for the project aProjectName, loading aCollectionOfNames (empty for its default groups)"

	^ (MetacelloProjectSpec project: MetacelloProject new)
		  repository: aRepositoryString;
		  name: aProjectName;
		  className: 'BaselineOf' , aProjectName;
		  loads: aCollectionOfNames;
		  yourself
]

{ #category : 'reading' }
MetacelloMVSGraph >> warnAboutBaselineOf: aCandidate in: aSandbox into: aProjectVersion [
	"Each text says what its kind does not already say (SystemVersion). The finding is about aCandidate, so the report names it"

	aSandbox imageQueries ifNotEmpty: [ :queries | aProjectVersion warning: #imageQuery text: (', ' join: queries) ].
	aSandbox usesRemovedMetacelloAPI ifTrue: [
		aProjectVersion warning: #removedAPI text: 'packageRepositoryURL, replaced by packageRepositoryURLForSpec:' ].
	aSandbox copiesProjects ifTrue: [ aProjectVersion warning: #copiedProject text: 'project:copyFrom:with:' ]
]
