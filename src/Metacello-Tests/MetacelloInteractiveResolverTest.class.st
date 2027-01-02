"
I test MetacelloInteractiveResolver, and the engine resolving, recording and loading from a resolution, with Metacello's test baselines already in the image (BaselineOfTestToLock1 requires TestToLock2), so nothing is fetched.
"
Class {
	#name : 'MetacelloInteractiveResolverTest',
	#superclass : 'MetacelloTestCase',
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'private' }
MetacelloInteractiveResolverTest >> devSpec: aName [
	"A root putting the test baseline aName in dev mode at http://dev.com"

	^ (MetacelloProjectSpec project: MetacelloProject new)
		  name: aName;
		  className: 'BaselineOf' , aName;
		  repository: 'http://dev.com';
		  loads: #(  );
		  beDev;
		  yourself
]

{ #category : 'private' }
MetacelloInteractiveResolverTest >> lock2Registration [

	^ MetacelloProjectRegistration projectSpec: ((MetacelloProjectSpec project: MetacelloProject new)
			   name: 'TestToLock2';
			   className: 'BaselineOfTestToLock2';
			   yourself)
]

{ #category : 'private' }
MetacelloInteractiveResolverTest >> lockSpec: aName [
	"The project spec of the test baseline aName, loading its default groups"

	^ (MetacelloProjectSpec project: MetacelloProject new)
		  name: aName;
		  className: 'BaselineOf' , aName;
		  repository: 'http://repo.com';
		  loads: #(  );
		  yourself
]

{ #category : 'private' }
MetacelloInteractiveResolverTest >> registrationNamed: aClassName [

	^ MetacelloProjectRegistry
		  registrationNamed: aClassName
		  ifPresent: [ :each | each ]
		  ifAbsent: [ self fail: aClassName , ' is not registered' ]
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> resolveDiamondOnConflict: aBlock [
	"TestDiamond reaches TestToLock2 twice: from http://v1.com (Left, first) and from http://v2.com (Right). aBlock handles the conflict between them"

	^ (Metacello new
		   baseline: 'TestDiamond';
		   repository: 'http://repo.com';
		   onConflict: aBlock;
		   resolve) projects detect: [ :each | each name = 'TestToLock2' ]
]

{ #category : 'private' }
MetacelloInteractiveResolverTest >> resolveLock1Loading: aCollection [

	^ MetacelloInteractiveResolver new
		  resolveRoots: { ((self lockSpec: 'TestToLock1')
				   loads: aCollection;
				   yourself) }
		  engine: MetacelloScriptEngine new
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testABareRootTakesTheProjectOfItsRegistry [
	"The resolver reads the registry it is given, not the image's"

	| registered root resolution |
	registered := (MetacelloProjectSpec project: MetacelloProject new)
		              name: 'TestToLock2';
		              className: 'BaselineOfTestToLock2';
		              repository: 'http://registered.com';
		              yourself.
	MetacelloPlatform current repository: 'http://registered.com' is: (self tonelRepositoryHolding: #( 'TestToLock2' )).
	root := (MetacelloProjectSpec project: MetacelloProject new)
		        name: 'TestToLock2';
		        className: 'BaselineOfTestToLock2';
		        loads: #(  );
		        yourself.

	resolution := MetacelloInteractiveResolver new
		              registry: (self registryInstalling: { registered });
		              resolveRoots: { root }
		              engine: MetacelloScriptEngine new.

	self deny: resolution hasErrors.
	self
		assert: (resolution projects detect: [ :each | each name = 'TestToLock2' ]) projectSpec repositoryDescriptions asArray
		equals: #( 'http://registered.com' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testABaselineKeepsTheLoadTypeOfItsProject [
	"BaselineOfTestAtomic overrides project to load atomically, as BaselineOfDisplay does for its cyclic packages: the baseline read from the repository keeps it"

	| resolution |
	resolution := Metacello new
		              baseline: 'TestAtomic';
		              repository: 'http://repo.com';
		              resolve.

	self assert: resolution roots first projectSpec project loadType equals: #atomic
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAPackageInTwoGroupsAskedIsRecordedOnce [
	"TestAtomicGroupsShared is asked for Core, then for default, which includes Core"

	| names |
	names := OrderedCollection new.
	(Metacello new
		 baseline: 'TestAtomicGroups';
		 repository: 'http://repo.com';
		 record) packageDirectivesDo: [ :each | names add: each packageName ].

	self assert: names asArray equals: #( 'AtomicCore' 'AtomicExtra' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testADependencyCycleIsAnErrorOfTheResolution [
	"TestCycleA requires TestCycleB, which requires TestCycleA: there is no order to load them in"
	self
		should: [
				Metacello new
					baseline: 'TestCycleA';
					repository: 'http://repo.com';
					record ]
		raise: MetacelloResolutionError
		withExceptionDo: [ :error |
				self
					assert: (error resolution errors collect: [ :each | each text ]) asArray
					equals: #( 'Dependency cycle: TestCycleA -> TestCycleB -> TestCycleA' ) ]
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testADevRootWinsOverTheRegisteredVersion [

	| resolution lock2 |
	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://registered.com';
		register.
	resolution := MetacelloInteractiveResolver new
		              resolveRoots: {
				              (self lockSpec: 'TestToLock1').
				              (self devSpec: 'TestToLock2') }
		              engine: MetacelloScriptEngine new.

	self deny: resolution hasErrors.
	lock2 := resolution projects detect: [ :each | each name = 'TestToLock2' ].
	self assert: lock2 projectSpec repositoryDescriptions asArray equals: #( 'http://dev.com' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testADevRootWinsOverTheVersionAReferenceAsks [
	"TestToLock1 asks for TestToLock2 at http://repo.com; TestToLock2 in dev mode at http://dev.com is taken instead"

	| resolution lock2 |
	resolution := MetacelloInteractiveResolver new
		              resolveRoots: {
				              (self lockSpec: 'TestToLock1').
				              (self devSpec: 'TestToLock2') }
		              engine: MetacelloScriptEngine new.
	self deny: resolution hasErrors.
	lock2 := resolution projects detect: [ :each | each name = 'TestToLock2' ].
	self assert: lock2 projectSpec repositoryDescriptions asArray equals: #( 'http://dev.com' ).
	self assert: (lock2 requests collect: [ :each | each requesterName ]) asArray equals: #( 'the script' 'TestToLock1' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadDoesNotRegisterALockedProjectItSkipsAsLoaded [

	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://repo.com';
		lock.

	Metacello new
		baseline: 'TestToLock1';
		repository: 'http://repo.com';
		loader: MetacelloTestLoader new;
		load.

	self deny: (self registrationNamed: 'BaselineOfTestToLock2') loadedInImage.
	self assert: (self registrationNamed: 'BaselineOfTestToLock2') locked
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadErrorListsEachErrorAfterItsKind [

	| error |
	error := [
		         Metacello new
			         baseline: 'TestToLock1';
			         repository: 'http://repo.com';
			         loader: MetacelloTestLoader new;
			         resolver: MetacelloFailingResolver new;
			         load.
		         nil ]
		         on: MetacelloResolutionError
		         do: [ :e | e ].

	self
		assert: error messageText
		equals: (String lf join: #( 'The resolution has errors, nothing was loaded:' '- cannotResolve: cannot resolve' ))
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadInstallsTheBaselinesTheResolverDidNotInstall [

	| loader |
	loader := MetacelloTestLoader new.
	Metacello new
		baseline: 'TestToLock1';
		repository: 'http://repo.com';
		loader: loader;
		resolver: MetacelloBaselineReadingResolver new;
		load.

	self
		assert: (loader loaded collect: [ :each | each key ]) asArray
		equals: #( 'Package1' 'TestToLockPackage1' 'TestToLockPackage2' 'BaselineOfTestToLock2' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadKeepsItsResolution [

	| metacello |
	metacello := Metacello new
		             baseline: 'TestToLock1';
		             repository: 'http://repo.com';
		             loader: MetacelloTestLoader new;
		             yourself.
	metacello load.

	self assert: (metacello resolution roots collect: [ :each | each projectSpec name ]) asArray equals: #( 'TestToLock1' ).
	self deny: metacello resolution hasErrors
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadRegistersAProjectOnlyRegisteredBeforeAsLoaded [

	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://repo.com';
		register.
	self deny: (self registrationNamed: 'BaselineOfTestToLock2') loadedInImage.

	Metacello new
		baseline: 'TestToLock1';
		repository: 'http://repo.com';
		loader: MetacelloTestLoader new;
		load.

	self assert: (self registrationNamed: 'BaselineOfTestToLock2') loadedInImage
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadRegistersEveryProjectAsLoaded [

	Metacello new
		baseline: 'TestToLock1';
		repository: 'http://repo.com';
		loader: MetacelloTestLoader new;
		load.

	#( 'BaselineOfTestToLock1' 'BaselineOfTestToLock2' ) do: [ :each |
			self assert:
				(MetacelloProjectRegistry
					 registrationNamed: each
					 ifPresent: [ :registration | registration loadedInImage ]
					 ifAbsent: [ false ]) ]
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadRegistersTheGroupsLoaded [

	Metacello new
		baseline: 'TestToLock1';
		repository: 'http://repo.com';
		loader: MetacelloTestLoader new;
		load.

	self
		assertCollection: (MetacelloProjectRegistry
				 registrationNamed: 'BaselineOfTestToLock2'
				 ifPresent: [ :registration | registration projectSpec loads ]
				 ifAbsent: [ nil ])
		hasSameElements: #( 'TestToLockPackage1' 'TestToLockPackage2' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadThatFailsKeepsItsResolution [

	| metacello |
	metacello := Metacello new
		             baseline: 'TestToLock1';
		             repository: 'http://repo.com';
		             loader: MetacelloTestLoader new;
		             resolver: MetacelloFailingResolver new;
		             yourself.
	self should: [ metacello load ] raise: MetacelloResolutionError.

	self assert: (metacello resolution errors collect: [ :each | each text ]) asArray equals: #( 'cannot resolve' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadWithACycleRegistersNothing [
	"TestCycleA requires TestCycleB, which requires TestCycleA. The resolver registers TestCycleB as it walks, but the load fails on the cycle: the registry is left as it was"

	| loader |
	loader := MetacelloTestLoader new.
	self
		should: [
			Metacello new
				baseline: 'TestCycleA';
				repository: 'http://repo.com';
				loader: loader;
				load ]
		raise: MetacelloResolutionError.

	self assert: loader loaded isEmpty.
	self assert: MetacelloProjectRegistry registry isEmpty
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testALoadWithResolutionErrorsLoadsNothing [

	| loader error |
	loader := MetacelloTestLoader new.
	error := [
		         Metacello new
			         baseline: 'TestToLock1';
			         repository: 'http://repo.com';
			         loader: loader;
			         resolver: MetacelloFailingResolver new;
			         load.
		         nil ]
		         on: MetacelloResolutionError
		         do: [ :e | e ].

	self assert: error isNotNil.
	self assert: (error resolution errors collect: [ :each | each text ]) asArray equals: #( 'cannot resolve' ).
	self assert: loader loaded isEmpty.
	self assert: MetacelloProjectRegistry registry isEmpty
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectAskedTwiceReadsItsBaselineOnce [
	"TestGroups and TestGroupsLate ask for TestGroupsShared from the same repository. With ignoreImage the loader has no cache, so it loads the baseline each time the resolver reads it"

	| loader |
	loader := MetacelloTestLoader new.
	Metacello new
		baseline: 'TestGroups';
		repository: 'http://repo.com';
		loader: loader;
		ignoreImage;
		resolve.

	self
		assert: (loader loaded collect: [ :each | each key ]) asArray
		equals: #( 'BaselineOfTestGroups' 'BaselineOfTestGroupsShared' 'BaselineOfTestGroupsLate' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectAskedTwiceRunsItsPreLoadAndPostLoadOnce [
	"TestGroupsShared, asked by TestGroups for Core and by TestGroupsLate for Tests, has a preLoad and a postLoad: they go around its first packages only, so they never wrap the packages of another project"
	| kinds |
	kinds := (Metacello new
		          baseline: 'TestGroups';
		          repository: 'http://repo.com';
		          record) loadDirectives collect: [ :each | each class name ].
	self
		assert: kinds asArray
		equals: #( #MetacelloPreLoadDirective #MetacelloPackageLoadDirective #MetacelloPostLoadDirective #MetacelloPackageLoadDirective #MetacelloPackageLoadDirective #MetacelloPackageLoadDirective )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectIsLoadedWhereEachGroupIsAsked [
	"TestGroups asks TestGroupsShared for Core and TestGroupsLate asks it for Tests: each group is loaded where it is asked, once"
	| names |
	names := OrderedCollection new.
	(Metacello new
		 baseline: 'TestGroups';
		 repository: 'http://repo.com';
		 record) packageDirectivesDo: [ :each | names add: each spec name ].
	self assert: names asArray equals: #( 'SharedCore' 'LatePackage' 'SharedTests' 'LateTests' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectIsRegisteredBeforeItsReferencesAreVisited [
	"TestCycleRoot requires TestCycleA, which the image has from http://registered.com. The handlers choose http://repo.com once. TestCycleA is registered with that choice before its references are visited: TestCycleB, requiring it back, finds that choice and nothing is asked again"

	| conflicts testCycleA |
	Metacello new
		baseline: 'TestCycleA';
		repository: 'http://registered.com';
		register.
	conflicts := 0.

	testCycleA := (Metacello new
		               baseline: 'TestCycleRoot';
		               repository: 'http://repo.com';
		               onConflict: [ :ex |
			               conflicts := conflicts + 1.
			               ex useIncoming ];
		               resolve) projects detect: [ :each | each name = 'TestCycleA' ].

	self assert: conflicts equals: 1.
	self assert: testCycleA projectSpec repositoryDescriptions asArray equals: #( 'http://repo.com' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectLoadedIsInstalled [

	self assert: (self lock2Registration
			 loadedInImage: true;
			 yourself) isInstalled
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectLoadedIsNotInstalledByTheLegacyRule [

	self deny: (self lock2Registration
			 loadedInImage: true;
			 yourself) isInstalledByLegacyRule
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectRegisteredWithoutItsPackagesIsNotInstalled [
	"TestToLockPackage1 and TestToLockPackage2 are not in the image"

	self deny: self lock2Registration isInstalled
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testAProjectWithoutPostLoadAskedTwiceIsRecorded [
	"TestNoHooksShared, asked by TestNoHooks for Core and by TestNoHooksLate for Tests, has no preLoad nor postLoad: it is recorded where each group is asked, with no hook directive"
	| directives |
	directives := (Metacello new
		          baseline: 'TestNoHooks';
		          repository: 'http://repo.com';
		          record) loadDirectives.
	self assert: (directives collect: [ :each | each spec name ]) asArray equals: #( 'NoHooksCore' 'NoHooksTests' 'NoHooksLatePackage' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testKeepsWhoRequiredAProject [

	| lock2 |
	lock2 := (self resolveLock1Loading: #(  )) projects detect: [ :each | each name = 'TestToLock2' ].

	self assert: (lock2 requests collect: [ :each | each requesterName ]) asArray equals: #( 'TestToLock1' ).
	self assertCollection: lock2 loadList hasSameElements: #( 'TestToLockPackage1' 'TestToLockPackage2' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testLeavesLockedProjectsOut [

	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://repo.com';
		lock.

	self assert: ((self resolveLock1Loading: #(  )) projects collect: [ :each | each name ]) asArray equals: #( 'TestToLock1' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testLegacyAProjectRegisteredWithItsPackagesInTheImageIsInstalled [
	"Metacello's own packages are in the image"

	| registration |
	registration := MetacelloProjectRegistration projectSpec: ((MetacelloProjectSpec project: MetacelloProject new)
			                 name: 'Metacello';
			                 className: 'BaselineOfMetacello';
			                 yourself).

	self assert: registration isInstalled.
	self assert: registration isInstalledByLegacyRule
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testOnlyTheGroupsAskedReachProjects [
	"Package1 alone requires no project"

	self
		assert: ((self resolveLock1Loading: #( 'Package1' )) projects collect: [ :each | each name ]) asArray
		equals: #( 'TestToLock1' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testRecordingFollowsTheResolution [

	| names |
	names := OrderedCollection new.
	(Metacello new
		 baseline: 'TestToLock1';
		 repository: 'http://repo.com';
		 record) packageDirectivesDo: [ :each | names add: each spec name ].

	self assert: names asArray equals: #( 'Package1' 'TestToLockPackage1' 'TestToLockPackage2' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testRegistersTheProjectsItChooses [

	self resolveLock1Loading: #(  ).

	self assert:
		(MetacelloProjectRegistry registrationNamed: 'BaselineOfTestToLock2' ifPresent: [ :each | true ] ifAbsent: [ false ])
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testResolveAnswersAResolutionWithErrors [

	| resolution |
	resolution := Metacello new
		              baseline: 'TestToLock1';
		              repository: 'http://repo.com';
		              resolver: MetacelloFailingResolver new;
		              resolve.

	self assert: resolution hasErrors
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testResolveAnswersTheResolution [

	| resolution |
	resolution := Metacello new
		              baseline: 'TestToLock1';
		              repository: 'http://repo.com';
		              resolve.

	self assertCollection: (resolution projects collect: [ :each | each name ]) hasSameElements: #( 'TestToLock1' 'TestToLock2' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testResolveRegistersNothing [

	Metacello new
		baseline: 'TestToLock1';
		repository: 'http://repo.com';
		resolve.

	self assert: MetacelloProjectRegistry registry isEmpty
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testResolvesEveryRootInTheOrderAsked [

	| resolution |
	resolution := MetacelloInteractiveResolver new
		              resolveRoots: {
				              (self lockSpec: 'TestToLock2').
				              (self lockSpec: 'TestToLock1') }
		              engine: MetacelloScriptEngine new.

	self assert: (resolution roots collect: [ :each | each name ]) asArray equals: #( 'TestToLock2' 'TestToLock1' ).
	self assertCollection: (resolution projects collect: [ :each | each name ]) hasSameElements: #( 'TestToLock1' 'TestToLock2' ).
	self deny: resolution hasErrors
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testResolvesTheRootAndWhatItRequires [

	| resolution |
	resolution := self resolveLock1Loading: #(  ).

	self assert: (resolution roots collect: [ :each | each name ]) asArray equals: #( 'TestToLock1' ).
	self assertCollection: (resolution projects collect: [ :each | each name ]) hasSameElements: #( 'TestToLock1' 'TestToLock2' ).
	self deny: resolution hasErrors
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testTheHandlersCanKeepTheFirstVersionAsked [

	| asked lock2 |
	asked := false.
	lock2 := self resolveDiamondOnConflict: [ :ex |
			         asked := true.
			         ex useLoaded ].

	self assert: asked.
	self assert: lock2 projectSpec repositoryDescriptions asArray equals: #( 'http://v1.com' )
]

{ #category : 'tests' }
MetacelloInteractiveResolverTest >> testTheHandlersChooseBetweenTwoVersionsAsked [

	| lock2 |
	lock2 := self resolveDiamondOnConflict: [ :ex | ex useIncoming ].

	self assert: lock2 projectSpec repositoryDescriptions asArray equals: #( 'http://v2.com' ).
	self
		assertCollection: (lock2 requests collect: [ :each | each requesterName ])
		hasSameElements: #( 'TestDiamondLeft' 'TestDiamondRight' )
]
