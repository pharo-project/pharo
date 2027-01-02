"
SUnit tests for random generator
"
Class {
	#name : 'RandomTest',
	#superclass : 'ClassTestCase',
	#instVars : [
		'gen'
	],
	#category : 'Random-Tests',
	#package : 'Random-Tests'
}

{ #category : 'coverage' }
RandomTest >> classToBeTested [

	^ Random
]

{ #category : 'private' }
RandomTest >> deviationOf: aCollection [
	"Answer the standard deviation of the numbers of aCollection."

	| mean |
	mean := aCollection average.
	^ (aCollection collect: [ :each | (each - mean) squared ]) average sqrt
]

{ #category : 'tests' }
RandomTest >> generateNewSequenceOfSize: aNumber withGenerator: aRandom [

	| results |
	results := OrderedCollection new.

	1 to: aNumber do: [ :_ |
	results add: (aRandom nextIntegerBetween: 0 and: 16r7FFFFFFF) ].

	^ results asArray
]

{ #category : 'running' }
RandomTest >> setUp [
	super setUp.
	gen := Random seed: 112629
]

{ #category : 'running' }
RandomTest >> tearDown [

	Random seedSource: nil.
	super tearDown
]

{ #category : 'tests' }
RandomTest >> testClockBasedSeedFollowsTheWallClock [
	"Copies of one saved image create their first generators as long after the VM started, with the same identity hashes: only the wall clock tells their seeds apart."

	| before |
	before := Time microsecondClockValue.
	self assert: (Random new seed bitXor: before) < (1 bitShift: 32)
]

{ #category : 'tests' }
RandomTest >> testDistribution [
	| results occurrences generator |
	1 to: 100 do: [ :i |
		results := Bag new.
		generator := Random new seed: 12345678+i.
		2000 timesRepeat: [ results add: (100 atRandom: generator) ].
		occurrences := Array new: 100 streamContents: [ :out |
			results doWithOccurrences: [ :element :occurrence |
				self assert: (element between: 1 and: 100).
				out nextPut: occurrence.
				self assert: (occurrence between: 5 and: 40) ] ].
		self assert: occurrences average equals: 20.
		self assert: occurrences stdev < 10]
]

{ #category : 'tests' }
RandomTest >> testNegativeAndLargeSeeds [

	| seeds |
	seeds := {
		0.
		-1.
		-42.
		16rFFFFFFFFFFFFFFFF.
		(1 bitShift: 64) + 12345.
		((1 bitShift: 128) + 98765) negated }.
	seeds do: [ :seed |
		| first second sample |
		first := Random seed: seed.
		second := Random seed: seed.
		sample := first next: 10.
		self assert: sample equals: (second next: 10).
		self assert: (sample allSatisfy: [ :each | each >= 0.0 and: [ each < 1.0 ] ]) ].
	self
		assert: ((Random seed: -1) next: 10)
		equals: ((Random seed: 16rFFFFFFFFFFFFFFFF) next: 10)
]

{ #category : 'tests' }
RandomTest >> testNext [

	10000 timesRepeat: [
		| next |
		next := gen next.
		self assert: (next >= 0).
		self assert: (next < 1).
	]
]

{ #category : 'tests' }
RandomTest >> testNextBetweenAnd [

	10000 timesRepeat: [
		| next |
		next := gen nextBetween: -10 and: 5.
		self assert: (next >= -10).
		self assert: (next < 5) ]
]

{ #category : 'tests' }
RandomTest >> testNextInteger [
	| int |
	int := gen nextInteger: 256.
	self assert: int isInteger.
	self assert: (int between: 1 and: 256)
]

{ #category : 'tests' }
RandomTest >> testNextIntegerBetweenAnd [

	10000 timesRepeat: [
		| next |
		next := gen nextIntegerBetween: -3 and: 5.
		self assert: next isInteger.
		self assert: (next between: -3 and: 5) ]
]

{ #category : 'tests' }
RandomTest >> testNextIntegerOnLargeInteger [

	| generator upper values |
	generator := Random seed: 42.
	upper := 2 raisedTo: 256.
	values := (1 to: 100) collect: [ :i | generator nextInteger: upper ].

	self assert: (values allSatisfy: [ :each | each isInteger and: [ each between: 1 and: upper ] ]).
	self assert: (values collect: [ :each | each \\ 2 ]) asSet size equals: 2.
	self assert: (values collect: [ :each | each \\ 1024 ]) asSet size > 1
]

{ #category : 'tests' }
RandomTest >> testNextIntegerOnLargeIntegerNonPowerOfTwo [

	| generator upper values intervalValue |
	generator := Random seed: 42.
	upper := (2 raisedTo: 31) + 12345.
	values := (1 to: 100) collect: [ :i | generator nextInteger: upper ].

	self assert: (values allSatisfy: [ :each | each isInteger and: [ each between: 1 and: upper ] ]).
	self assert: (values collect: [ :each | each \\ 2 ]) asSet size equals: 2.

	intervalValue := (0 to: (2 raisedTo: 256) - 1) atRandom: generator.
	self assert: intervalValue isInteger.
	self assert: (intervalValue between: 0 and: (2 raisedTo: 256) - 1)
]

{ #category : 'tests' }
RandomTest >> testNextInto [
	| array |
	array := Array new: 8.
	array := gen next: 8 into: array.
	self assert: (array allSatisfy: [ :each | each isFloat and: [ each >= 0 and: [ each < 1 ] ] ])
]

{ #category : 'tests' }
RandomTest >> testNextNormalFollowsTheBellCurve [
	"About 68% of the values are within one deviation of the mean, 95% within two."

	| samples |
	samples := (1 to: 20000) collect: [ :_ | gen nextNormal ].
	self assert: ((samples count: [ :each | each abs < 1 ]) / samples size closeTo: 0.6827 precision: 0.02).
	self assert: ((samples count: [ :each | each abs < 2 ]) / samples size closeTo: 0.9545 precision: 0.01)
]

{ #category : 'tests' }
RandomTest >> testNextNormalHasMeanZeroAndDeviationOne [

	| samples |
	samples := (1 to: 20000) collect: [ :_ | gen nextNormal ].
	self assert: (samples average closeTo: 0 precision: 0.03).
	self assert: ((self deviationOf: samples) closeTo: 1 precision: 0.03)
]

{ #category : 'tests' }
RandomTest >> testNextNormalIsReproducibleWithASeed [

	| other |
	other := Random seed: 112629.
	10 timesRepeat: [ self assert: gen nextNormal equals: other nextNormal ]
]

{ #category : 'tests' }
RandomTest >> testNextNormalMeanDeviationScalesTheSamples [

	| samples |
	samples := (1 to: 20000) collect: [ :_ | gen nextNormalMean: 200 deviation: 25 ].
	self assert: (samples average closeTo: 200 precision: 1).
	self assert: ((self deviationOf: samples) closeTo: 25 precision: 1)
]

{ #category : 'tests' }
RandomTest >> testNilSeedSourceLeavesTheSeedToTheClock [
	"A source that answers nil leaves the generator to the clock: its seed is not the one of the source, and generators created at different moments have different seeds."

	| source first second third |
	source := RandomTestSeedSource seeds: #( 42 ).
	self withSeedSource: source do: [
		first := Random new.
		second := Random new ].
	(Delay forMilliseconds: 2) wait.
	self withSeedSource: source do: [ third := Random new ].
	self assert: first seed equals: 42.
	self deny: second seed = 42.
	self deny: third seed = second seed
]

{ #category : 'tests' }
RandomTest >> testPrimitiveRandomGeneration1 [

	self
		assert:
		(self generateNewSequenceOfSize: 100 withGenerator: (gen seed: 42))
		equals:
			#( 1123384278 1795671209 1924641435 1143034755 1974427309
			   1757328946 1271345452 1441777623 2062288904 2131966645
			   898244057 1731076225 106581468 2027215766 1693907025 251273835
			   872213210 736288324 449296931 1097054660 1174969416 1493913367
			   727525072 1895983019 2045651843 601924129 790240170 274078875
			   85460756 661429448 1551229168 1346782475 331806902 2001698278
			   1653883637 969082088 58484890 877451631 106813142 879896758
			   1465586082 23970619 222390255 1872327836 132911854 169678554
			   685616442 1905681248 1101299353 543443413 10498198 1567420440
			   8429346 246076037 463063522 1131711124 352105423 1100034716
			   1647334895 972870151 1415116872 419609241 810313841 1259894043
			   1073135744 969363312 1568528795 664453680 1680803242 460188684
			   1401049631 1589666895 324952468 2133811574 2125455444 1469931429
			   387789563 881643062 1751561152 16000064 56618491 1697760127
			   1756201022 566280575 1702381265 413278598 514120285 2138146072
			   1826857778 878121720 1338240606 1068671382 403284681 815313315
			   391109809 395500445 774308967 509549754 1714383213 1069569682 )
]

{ #category : 'tests' }
RandomTest >> testPrimitiveRandomGeneration2 [

	self
		assert: (self
				 generateNewSequenceOfSize: 100
				 withGenerator: (gen seed: 4112000))
		equals:
			#( 911034467 623064739 2069461119 1776170644 2133203577 1730457956
			   324747982 363675164 1904345172 1621255112 1297556496 23505356
			   1355834468 160610595 1617487803 1039549212 1846883319 2010354200
			   476369801 171757954 989848022 1603079100 1314026991 1454207784
			   2078473025 227444708 504950213 1345591439 600653439 449189537
			   324817986 914192558 1239256601 395373279 501565559 256583195
			   715973605 1269777629 314601761 1690741703 155672304 2037828346
			   1973102905 1150196189 546648478 1888933509 521133230 1757563876
			   1339955536 431524952 704934916 1711974879 70559250 1982829667
			   1110020946 1707037755 1973351774 1942247750 1217323071
			   1125713023 1148575093 364025800 2112712187 1191251157 1293701689
			   1325582175 848888591 1835433750 198980106 1331838368 602369642
			   1749496722 1726468786 1537953647 395924263 190370818 949685575
			   1337449940 918067889 2043992072 374792107 865520841 798576892
			   554778780 755314185 616251642 1095303820 1762283268 207097256
			   1698265582 657252139 1166599601 1256604542 1336871508 98506035
			   1267254030 2056734050 1359495350 1088203006 1024528242 )
]

{ #category : 'tests' }
RandomTest >> testPrimitiveRandomGeneration3 [

	self
		assert:
		(self
			 generateNewSequenceOfSize: 100
			 withGenerator: (gen seed: 123456))
		equals:
			#( 566038743 1171143710 196292920 1669880209 1144641032 1992765256
			   659093549 14218717 2061950801 1678079829 1578110325 1879404830
			   1933870707 434085891 341950436 625432323 1134678563 859685437
			   1236225730 315560151 852048096 1922244605 925650437 504664098
			   1260282598 465193379 245828783 279261993 1902667837 5944093
			   2136271957 1094758864 329209476 105592850 1897929857 1913195112
			   821050896 643503696 776471402 1415619124 700430832 355145952
			   1353942448 1074383166 2140513849 159165778 932788109 673910915
			   1417469399 258047532 939982909 2086845843 1112252639 1003572104
			   1719096493 2029507176 685431625 1070730662 833670055 2041486110
			   968545889 1011430722 1287709220 885237954 1257267839 2003737035
			   935102566 1481687452 1302662897 1254412380 1759700629 1564192767
			   661511340 227189186 302694750 1035479791 876735686 1001817412
			   1647194895 440089346 331642580 1825295173 617063505 10834473
			   863891414 1393364432 1164413488 1487711579 717709665 981313536
			   1334721008 1303947308 627686644 2053289872 878240920 891827854
			   498333902 399158151 832415416 1705443437 )
]

{ #category : 'tests' }
RandomTest >> testRandomIsRegisteredForTheSessionStartUp [

	self assert: (SessionManager default systemCategory prioritizedList anySatisfy: [ :each | each handlerId = #Random ])
]

{ #category : 'tests' }
RandomTest >> testSeedColonIgnoresTheSeedSource [

	| source random |
	source := RandomTestSeedSource seeds: #( 11 22 ).
	self withSeedSource: source do: [ random := Random seed: 42 ].
	self assert: random seed equals: 42.
	self assert: source remaining equals: 2
]

{ #category : 'tests' }
RandomTest >> testSeedSourceIsDroppedWhenTheImageStarts [

	| previous |
	previous := Random seedSource.
	[ Random seedSource: (RandomTestSeedSource seeds: #( 5 )).
	Random startUp: true.
	self assert: Random seedSource isNil ] ensure: [ Random seedSource: previous ]
]

{ #category : 'tests' }
RandomTest >> testSeedSourceSeedsNewGenerators [

	| source first second |
	source := RandomTestSeedSource seeds: #( 11 22 ).
	self withSeedSource: source do: [
		first := Random new.
		second := Random new ].
	self assert: first seed equals: 11.
	self assert: second seed equals: 22.
	self assert: (first next: 5) equals: ((Random seed: 11) next: 5).
	self assert: (second next: 5) equals: ((Random seed: 22) next: 5)
]

{ #category : 'tests' }
RandomTest >> testSeedSourceSeedsSharedRandom [

	| source random expected |
	source := RandomTestSeedSource seeds: #( 33 ).
	self withSeedSource: source do: [ random := SharedRandom new ].
	expected := SharedRandom seed: 33.
	self assert: random seed equals: 33.
	self
		assert: ((1 to: 5) collect: [ :each | random next ])
		equals: ((1 to: 5) collect: [ :each | expected next ])
]

{ #category : 'tests' }
RandomTest >> testSeedSourceSurvivesASaveOfTheRunningImage [

	| previous source |
	previous := Random seedSource.
	source := RandomTestSeedSource seeds: #( 5 ).
	[ Random seedSource: source.
	Random startUp: false.
	self assert: Random seedSource identicalTo: source ] ensure: [ Random seedSource: previous ]
]

{ #category : 'tests' }
RandomTest >> testSettingNilSeedSourceBringsTheClockBack [

	| source random |
	source := RandomTestSeedSource seeds: #( 5 5 ).
	Random seedSource: source.
	self assert: Random seedSource identicalTo: source.
	Random seedSource: nil.
	self assert: Random seedSource isNil.
	random := Random new.
	self deny: random seed = 5.
	self assert: source remaining equals: 2
]

{ #category : 'tests' }
RandomTest >> testSharedRandomStartUpDropsTheGlobalGenerator [

	| before |
	before := SharedRandom globalGenerator.
	self assert: SharedRandom globalGenerator identicalTo: before.
	SharedRandom startUp: false.
	self deny: SharedRandom globalGenerator identicalTo: before.
	before := SharedRandom globalGenerator.
	SharedRandom startUp: true.
	self deny: SharedRandom globalGenerator identicalTo: before
]

{ #category : 'tests' }
RandomTest >> testSharedRandomStartUpDropsTheSeedSourceToo [

	| previous |
	previous := Random seedSource.
	[ Random seedSource: (RandomTestSeedSource seeds: #( 5 )).
	SharedRandom startUp: true.
	self assert: Random seedSource isNil ] ensure: [ Random seedSource: previous ]
]

{ #category : 'tests' }
RandomTest >> testShuffledFollowsTheSeedSource [

	| source first second |
	source := RandomTestSeedSource seeds: #( 7 7 ).
	self withSeedSource: source do: [
		first := #( 1 2 3 4 5 6 7 8 ) shuffled.
		second := #( 1 2 3 4 5 6 7 8 ) shuffled ].
	self assert: first equals: second.
	self
		assert: first
		equals: (#( 1 2 3 4 5 6 7 8 ) shuffledBy: (Random seed: 7))
]

{ #category : 'tests' }
RandomTest >> testSharedRandomNextInto [
	"The shared generator draws a batch under its mutex, which #next takes too: it must neither block nor change the numbers."

	| expected |
	self timeLimit: 2 seconds.
	expected := (Random seed: 42) next: 5.
	self assert: ((SharedRandom seed: 42) next: 5) equals: expected.
	self assert: ((SharedRandom seed: 42) next: 5 into: (Array new: 5)) equals: expected
]

{ #category : 'tests' }
RandomTest >> testUnixRandomGeneratorSeed [
	"the test is very slow on the CI (>2 minutes)"
	self skipOnPharoCITestingEnvironment.
	gen useUnixRandomGeneratorSeed.
	100 timesRepeat: [ | next |
			next := gen next.
			self assert: next >= 0.
			self assert: next < 1 ]
]

{ #category : 'tests' }
RandomTest >> testWithFloatAsSeed [
	
	|r|
	
	r := Random seed: 10.5.
	
	self assert: r seed equals: 10.
]

{ #category : 'private' }
RandomTest >> withSeedSource: aSeedSource do: aBlock [
	"Keep the time the source is in place short: every generator created with #new in the image asks it. The source that was in place before comes back afterwards"

	| previous |
	previous := Random seedSource.
	Random seedSource: aSeedSource.
	^ aBlock ensure: [ Random seedSource: previous ]
]
