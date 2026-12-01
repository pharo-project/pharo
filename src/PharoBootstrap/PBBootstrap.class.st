"
I am the entry point of the bootstrap of a Pharo image. I run in the host image and I build, from the sources of a Pharo repository, the smallest image described by `BaselineOfPharoBootstrap`, together with the files needed to finish building the image (the Hermes binary packages, the Monticello packages and the list of the protocols of the kernel methods).

The bootstrap happens in two phases:
- `#prepareBootstrap` loads the baselines to bootstrap, exports the packages of the repository and builds a Ring model of the kernel
- `#createImage` gives this model to an image builder (see `PBAbstractImageBuilder`) that creates the objects of the new image in a simulated VM and writes the image file

Example:

```
(PBBootstrap for64Bits
	versionInfo: ((PBVersionInfo fromLongGitDescribe: 'v15.0.0-21-g975b') buildNumber: 42; yourself);
	repositoryLocation: 'path/to/pharo' asFileReference;
	imageName: 'bootstrap.image';
	yourself) bootstrap
```

`#fromCommandLine` builds an instance from the arguments given by the bootstrap scripts.
"
Class {
	#name : 'PBBootstrap',
	#superclass : 'Object',
	#instVars : [
		'architecture',
		'imageReference',
		'buildNumber',
		'originRepository',
		'ringEnvironment',
		'versionInfo',
		'repositoryLocation',
		'logger'
	],
	#category : 'PharoBootstrap',
	#package : 'PharoBootstrap'
}

{ #category : 'instance creation' }
PBBootstrap class >> for32Bits [

	^ self forArchitecture: '32'
]

{ #category : 'instance creation' }
PBBootstrap class >> for64Bits [

	^ self forArchitecture: '64'
]

{ #category : 'instance creation' }
PBBootstrap class >> forArchitecture: architecture [

	^ super new
		architecture: architecture;
		yourself
]

{ #category : 'instance creation' }
PBBootstrap class >> forArchitecture: architecture buildNumber: buildNumber versionInfo: versionInfo [
	
	^ super new
		architecture: architecture;
		versionInfo: versionInfo;
		imageName: 'bootstrap.image';
		yourself
]

{ #category : 'instance creation' }
PBBootstrap class >> fromCommandLine [
	| options architecture buildNumber versionInfo |
	options := CommandLineArguments new.
	architecture := options optionAt: 'ARCH' ifAbsent: [ '32' ].
	buildNumber := options optionAt: 'BUILD_NUMBER'
		ifPresent: [ :read | Number readFrom: read ifFail: [ -1 ] ]
		ifAbsent: [ -1 ].
	versionInfo := options optionAt: 'VERSION_INFO' ifAbsent: [ self error: 'Must provide VERSION_INFO in the form of a git describe --long' ].
	
	('    [+] Bootstrapping for a ' , architecture , '-bit architecture') traceCr.
	('    [+] Build number: ' , buildNumber asString) traceCr.
	('    [+] VersionInfo: ' , versionInfo) traceCr. 
	
	versionInfo := (PBVersionInfo fromLongGitDescribe: versionInfo)
		buildNumber: buildNumber;
		yourself.
	
	^ self forArchitecture: architecture buildNumber: buildNumber versionInfo: versionInfo
]

{ #category : 'instance creation' }
PBBootstrap class >> new [

	self error: 'Please use one of the factory methods #for32Bits or #for64Bits'
]

{ #category : 'instance creation' }
PBBootstrap class >> repositoryLocation [
	"Returns the location of the repository that we want to bootstrap, which is usually the working directory. Can be overridden if BOOTSTRAP_REPOSITORY is specified"

	^ (OSEnvironment current at: 'BOOTSTRAP_REPOSITORY' ifAbsent: [ '.' ]) asFileReference
]

{ #category : 'package-names' }
PBBootstrap >> allPackagesForHermes [

	^ self packagesOfBaselineGroup: 'hermesPackageNames'
]

{ #category : 'accessing' }
PBBootstrap >> architecture: aString [

	architecture := aString
]

{ #category : 'bootstrapping' }
PBBootstrap >> bootstrap [

	logger
		execute: [
			logger log: '[+] Preparing bootstrap'.
			self prepareBootstrap.

			logger log: '[+] Creating image on which bootstrapping will take place'.
			[ self createImage ]
				on: AssertionFailure
				do: [ :e | e resume ].

			logger log: '[+] Initializing image for bootstrapping'.
			self initializeImage ]
		logged: 'Bootstrap process'
]

{ #category : 'accessing' }
PBBootstrap >> bootstrapBaseline [
	"The baseline is looked up by name because #ensureBaselineOfPharoBootstrap reloads it from the repository to bootstrap."

	^ self class environment at: #BaselineOfPharoBootstrap
]

{ #category : 'package-names' }
PBBootstrap >> bootstrapBaselineNames [
	"The baselines loaded into this image to compute the package lists of the bootstrap"

	^ #( #BaselineOfKernel #BaselineOfCompiler #BaselineOfTraits #BaselineOfFileSystem #BaselineOfMonticello #BaselineOfPharoBootstrap
	     #BaselineOfMetacello BaselineOfCompression BaselineOfZincHTTP BaselineOfZodiac )
]

{ #category : 'accessing' }
PBBootstrap >> bootstrapCacheDirectory [

	^ (OSEnvironment current at: 'BOOTSTRAP_CACHE' ifAbsent: [ 'bootstrap-cache' ]) asFileReference ensureCreateDirectory
]

{ #category : 'accessing' }
PBBootstrap >> buildNumber [

	^ buildNumber
]

{ #category : 'accessing' }
PBBootstrap >> buildNumber: aBuildNumber [

	buildNumber := aBuildNumber
]

{ #category : 'preparation' }
PBBootstrap >> createHermesPackageListFiles [
	"In order to not duplicate the packages to load by hermes in the baselines and in the build.sh file, we export the list of packages to load in files."

	| toExport |
	logger log: '[+] Exporting Binary Packages'.
	toExport := Dictionary newFrom: {
		            ('hermesAdditionalKernelPackages.txt' -> BaselineOfKernel additionalPackagesPackageNames).
		            ('hermesCompilerPackages.txt' -> BaselineOfCompiler corePackageNames).
		            ('hermesFileSystemPackages.txt' -> BaselineOfFileSystem corePackageNames).
		            ('hermesTraitsPackages.txt' -> BaselineOfTraits corePackageNames).
		            ('hermesMonticelloPackages.txt'
		             -> (BaselineOfCompression corePackageNames , BaselineOfZincHTTP corePackageNames , BaselineOfZodiac corePackageNames
			              , BaselineOfMonticello corePackageNames)).
		            ('hermesMetacelloPackages.txt' -> BaselineOfMetacello corePackageNames) }.

	toExport keysAndValuesDo: [ :fileName :packageNames |
		self bootstrapCacheDirectory / fileName writeStreamDo: [ :stream |
			packageNames do: [ :package |
				stream
					nextPutAll: package;
					nextPutAll: '.hermes ' ] ] ]
]

{ #category : 'bootstrapping' }
PBBootstrap >> createImage [

	| builder |
	builder := PBAbstractImageBuilder forArchitecture: architecture.
	builder logger: logger.
	builder versionInfo: versionInfo.
	builder imageFileReference: imageReference.
	builder systemDefinition: ringEnvironment.
	builder espellBackend instanceVariableMapping: (PBInstanceVariableMapping onEnvironment: ringEnvironment).
	builder bootstrap
]

{ #category : 'pre-requisites' }
PBBootstrap >> ensureBaselineOfPharoBootstrap [
	"Update metacello, then install the baselines"

	logger log: '[+] Patching Monticello'.
	self updateMonticello.

	logger log: '[+] Loading new Metacello'.
	self updatedMetacelloPackageNames do: [ :p |
		"Flush the origin repository in between loads.
		Reloading monticello and metacello could leave dangling repositories"
		originRepository := nil.
		self updateBootstrapPackage: p ].

	logger log: '[+] Loading Baselines to Bootstrap'.
	self bootstrapBaselineNames do: [ :baselineName | self updateBootstrapPackage: baselineName ]
]

{ #category : 'preparation' }
PBBootstrap >> exportAllPackagesIntoMcz [

	logger log: '[+] Exporting Source packages'.
	self mczCache directory ensureDeleteAll; ensureCreateDirectory.
	self packagesToExportAsMCZ do: [ :packageName |
		self exportIntoMcz: packageName ].
]

{ #category : 'preparation' }
PBBootstrap >> exportIntoMcz: aPackageName [

	self mczCache storeVersion: (self originRepository loadVersionFromFileNamed: aPackageName).
]

{ #category : 'preparation' }
PBBootstrap >> exportKernelProtocols [
	"This method exports all protocols of the methots in the kernel in a single text file to be easily readed and imported from the 'in-midst of initialization' image."
		
	logger log: '[+] Exporting Kernel Protocols'.
	self exportProtocolsFor: self kernelPackageNames to: self bootstrapCacheDirectory / 'protocolsKernel.txt'.
	
	
]

{ #category : 'preparation' }
PBBootstrap >> exportProtocolsFor: packageNames to: protocolsFile [

	"This methods takes the packages from the (filetree) origin repository, reads all methods in these packages and export the their protocols in a single text file with the following format:
		[className]\tab[class is meta?]\tab[selector]\tab[protocol]."
		
	| originRepository |
	originRepository := self originRepository.
	protocolsFile ensureDelete.
	protocolsFile writeStreamDo: [:stream | | versions |
		versions := originRepository directory directories sorted.
		versions
			select: [ :file | packageNames includes: file basenameWithoutExtension ]
			thenDo: [:file | | version |
		    version := originRepository versionWithInfo: (originRepository versionInfoFromVersionNamed: file basenameWithoutExtension).
		    (version snapshot definitions select: #isMethodDefinition) do: [:def |
		      stream nextPutAll: def className asString; tab.
		      stream nextPutAll: def classIsMeta asString; tab.
		      stream nextPutAll: def selector asString; tab.
		      stream nextPutAll: def category asString; cr ]]]
]

{ #category : 'preparation' }
PBBootstrap >> exportSourcePackageNames [
	"Exports the names of the source packages read by the bootstrap, one per line, for the key of the bootstrap cache"

	| file |
	logger log: '[+] Exporting the names of the source packages'.
	file := self bootstrapCacheDirectory / 'bootstrapSourcePackages.txt'.
	"writeStreamDo: does not truncate an existing file"
	file ensureDelete.
	file writeStreamDo: [ :stream |
		self sourcePackageNames do: [ :name |
			stream
				nextPutAll: name;
				lf ] ]
]

{ #category : 'preparation' }
PBBootstrap >> generateHermesFiles [
	| oldPackage hePackage writer |
	self hermesPackageNames
		do: [ :packageName | 
			oldPackage := ringEnvironment ask packageNamed: packageName.
			hePackage := HERing2ToHermesBuilder new visitPackage: oldPackage.
			writer := HEBinaryReaderWriter new
				stream: (File openForWriteFileNamed: (self bootstrapCacheDirectory / packageName , 'hermes') fullName);
				yourself.
			hePackage writeInto: writer.
			writer flush.
			writer close]
]

{ #category : 'package-names' }
PBBootstrap >> hermesPackageNames [

	^ self packagesOfBaselineGroup: 'ToLoadByHermes'
]

{ #category : 'accessing' }
PBBootstrap >> imageName: aString [ 
	
	imageReference := (self bootstrapCacheDirectory / aString) asFileReference
]

{ #category : 'initialization' }
PBBootstrap >> initialize [
	super initialize.
	logger := PBLogger new
]

{ #category : 'initialization' }
PBBootstrap >> initializeImage [
	
]

{ #category : 'package-names' }
PBBootstrap >> kernelPackageNames [

	^ self packagesOfBaselineGroup: 'Kernel'
]

{ #category : 'accessing' }
PBBootstrap >> mczCache [
	
	^ MCDirectoryRepository new directory: (self bootstrapCacheDirectory / 'pharo-local' / 'package-cache') ensureCreateDirectory
]

{ #category : 'accessing' }
PBBootstrap >> originRepository [
	| repositoryReference |
	repositoryReference := self repositoryLocation / 'src'.

	^ originRepository
		ifNil: [ originRepository := TonelRepository new
				directory: repositoryReference;
				yourself]
]

{ #category : 'package-names' }
PBBootstrap >> packagesOfBaselineGroup: aGroupName [

	| record |
	record := Metacello new
		baseline: 'PharoBootstrap';
		repository: ('tonel://' , self originRepository directory fullName);
		ignoreImage;
		silently;
		onConflictUseIncoming;
		record: aGroupName.
	^ record collect: [ :s | s packageName ]
]

{ #category : 'package-names' }
PBBootstrap >> packagesToExportAsMCZ [

	^ self packagesOfBaselineGroup: 'ToExportAsMCZ'
]

{ #category : 'preparation' }
PBBootstrap >> prepareBootstrap [

	self
		ensureBaselineOfPharoBootstrap;
		exportKernelProtocols;
		exportSourcePackageNames;
		exportAllPackagesIntoMcz;
		createHermesPackageListFiles;
		prepareEnvironmentForHermes;
		generateHermesFiles;
		prepareEnvironmentForExport
]

{ #category : 'preparation' }
PBBootstrap >> prepareEnvironmentForExport [

	| allPackages |
	logger log: '[+] Cleaning bootstrap model'.
	allPackages := ringEnvironment ask packages collect: #name.

	(allPackages reject: [ :x | self kernelPackageNames includes: x ]) do: [ :x |
			| p |
			p := ringEnvironment ask packageNamed: x.
			p extensionMethods do: [ :e | e methodClass removeLocalMethod: e ].
			p definedBehaviors do: [ :e |
					ringEnvironment removeBehavior: e.
					ringEnvironment removeBehavior: e classSide ].
			ringEnvironment removePackage: p ].

	ringEnvironment cleanGlobalVariables.
	ringEnvironment addGlobalsNamed: #( #Smalltalk #Transcript #Undeclared #TextConstants #Processor ).
	ringEnvironment clean
]

{ #category : 'preparation' }
PBBootstrap >> prepareEnvironmentForHermes [
	ringEnvironment := self originRepository asRing2EnvironmentWith: self allPackagesForHermes.
	ringEnvironment fixProtoObjectClassSuperclass.
	ringEnvironment addGlobalsNamed: #(Smalltalk Transcript Processor Sensor Undeclared TextConstants).
	ringEnvironment clean
]

{ #category : 'accessing' }
PBBootstrap >> repositoryLocation [

	^ repositoryLocation ifNil: [ self class repositoryLocation ]
]

{ #category : 'accessing' }
PBBootstrap >> repositoryLocation: aFileReference [

	repositoryLocation := aFileReference
]

{ #category : 'package-names' }
PBBootstrap >> sourcePackageNames [
	"The packages of the repository read by the bootstrap: a change in any of them must change the key of the bootstrap cache (see bootstrap/scripts/bootstrap-cache.sh).
	BaselineOfPharoBootstrapProcess and PharoBootstrap are the tools loaded by prepare_image.st."

	^ (Set new
		   addAll: #( 'BaselineOfPharoBootstrapProcess' 'PharoBootstrap' );
		   addAll: self updatedMetacelloPackageNames;
		   addAll: (self bootstrapBaselineNames collect: [ :each | each asString ]);
		   addAll: self allPackagesForHermes;
		   yourself) asSortedCollection asArray
]

{ #category : 'preparation' }
PBBootstrap >> updateBootstrapPackage: packageName [
	"Load the package named packageName of the bootstrapped version.
	This is used to update bootstrap packages to newer versions of the system seamlessly."

	"Force an empty unload in MCOrganizationDefinition to allow reloading monticello"

	| old package |
	old := MCMethodDefinition initializersEnabled.

	[ "Disable initializers. We don't care for them in the bootstrap.
		If they have important side effects for the bootstrap we should refactor that code to remove the side effects"
		MCMethodDefinition initializersEnabled: false.

		package := self class packageOrganizer packageNamed: packageName ifAbsent: [ nil ].
		package ifNotNil: [ package removeFromSystem ].

		(self originRepository versionWithInfo: (self originRepository versionInfoFromVersionNamed: packageName)) load

	] ensure: [ MCMethodDefinition initializersEnabled: old ]
]

{ #category : 'pre-requisites' }
PBBootstrap >> updateMonticello [

	MCClassDefinition compile: 'kindOfSubclass
	type = #normal ifTrue: [^ '' subclass: ''].
	type = #words ifTrue: [^ '' variableWordSubclass: ''].
	type = #variable ifTrue: [^ '' variableSubclass: ''].
	type = #bytes ifTrue: [^ '' variableByteSubclass: ''].
	type = #weak ifTrue: [^ '' weakSubclass: '' ].
	type = #compiledMethod ifTrue: [^ '' compiledMethodSubclass: '' ].
	type = #immediate ifTrue: [ ^ '' immediateSubclass: '' ].
	type = #ephemeron ifTrue: [ ^ '' ephemeronSubclass: '' ].
	type = #DoubleByteLayout ifTrue: [ ^'' variableDoubleByteSubclass: '' ].
	type = #DoubleWordLayout ifTrue: [ ^'' variableDoubleWordSubclass: '' ].
	"To support user defined layouts (load them as normal classes), we just return the default"
	^ '' subclass: '''
]

{ #category : 'package-names' }
PBBootstrap >> updatedMetacelloPackageNames [
	"The Metacello packages replaced in this image by their version in the repository"

	^ #( 'MonticelloTonel-Core' 'Metacello-Core' )
]

{ #category : 'accessing' }
PBBootstrap >> versionInfo [
	^ versionInfo
]

{ #category : 'accessing' }
PBBootstrap >> versionInfo: anObject [
	versionInfo := anObject
]
