"
I am a subclass of `TestCase` that implements support for parametrized tests.
A parametrized tests is a test that is run with different configurations.
These configurations are generated from a Matrix.

### How to 
To define parametrized tests just extend this class as a normal test, 
add accessors for the properties to configure and implement the class side method `testParameters`.

When the test class is executed a `TestSuite` is generated with an instance for each of the configured cases. These instances are populated using the accessors to the described properties. 

The class side method `testParameters` returns a test matrix. 
A Matrix offers two protocols: 
- `addCase:` to define an explicit configuration of parameters 
- `forSelector: addOptions:` to define all possible value of a parameter

#### Matrix with some configurations

```
PaSelectedCasesExampleTest class >> testParameters

	^ ParametrizedTestMatrix new
		addCase: { #number1 -> 2. #number2 -> 1.0. #result -> 3 };
		addCase: { #number1 -> (2/3). #number2 -> (1/3). #result -> 1 };
		yourself
```

#### Matrix with all combinations
This test matrix can be generated with cartesian product configurations or a set of well known cases.

An example of #testParameters is: 

```
PaSimpleMatrixExampleTest class >> testParameters

	^ ParametrizedTestMatrix new
		forSelector: #option1 addOptions: #(a b c);
		forSelector: #option2 addOptions: {[1].[2].[3]};
		yourself.
``` 

Each option is constituted from a set of possible values and a selector that is the name of the property to set in the test case instance.

Also each option can be a literal or a block to generate that value. The block has an optional parameter, the parameter is the test case to configure.

In this example the generated cases will be 9. One per each combination of #option1 and #option2. 
The test Case should have a setter for 

Check the `PaSimpleMatrixExampleTest` and  `PaSelectedCasesExampleTest` to see how to use the different possible configurations.

### One method, several cases
Let's take a test class with this matrix and this test:

```
MyNumberTest class >> testParameters

	^ ParametrizedTestMatrix new
		forSelector: #number addOptions: #(1 2 3);
		yourself

MyNumberTest >> testIsOdd

	self assert: number odd
```

There is one method and three cases: `number` is 1, 2 or 3. The second case fails.

In SUnit, a test that can run is an instance of the test class. So one case is one instance, and the suite is the list of these instances. The suite gives the parameters to each instance:
- `MyNumberTest suite` has the cases of all the methods.
- `MyNumberTest suiteForSelector: #testIsOdd` has the three cases of one method.
- `MyNumberTest selector: #testIsOdd` creates one instance by hand. Nobody gives it parameters, so it is not one of the cases. Do not run it: use the suites, or `MyNumberTest run: #testIsOdd`, which runs the three cases.

### The history of the cases
A test class remembers the last status of its methods, and the tools use it to show the test icons. This history (see `TestCase class>>#history`) knows the methods, not the cases:

```
#passed -> {}    #failures -> { testIsOdd }    #errors -> {}
```

The three cases share this one place. If each case just wrote its status there, the last one would win: the third case passes, and the failure of the second one is lost.

So my classes also keep a row for each method, with the status of each case (see `caseStatusesOf:`):

```
testIsOdd -> #( #passed #failures #passed )
```

When a case ends, its status is written in its place in the row, and the method gets the worst status of the row: an error, else a failure, else passed.

An instance needs two things to write in the row:
- `caseIndex`, its position in the matrix, is its place in the row. The values of the parameters cannot tell which case it is, because they can be blocks, and the matrix can create new blocks each time it is built.
- `numberOfCases` is the size of the row. When it changes, the row starts again. If the third case failed and its parameter is then removed, nothing writes in the third place anymore, and the method would stay failed.
"
Class {
	#name : 'ParametrizedTestCase',
	#superclass : 'TestCase',
	#instVars : [
		'parametersToUse',
		'caseIndex',
		'numberOfCases'
	],
	#classInstVars : [
		'caseStatuses'
	],
	#category : 'SUnit-Core-Parametrized',
	#package : 'SUnit-Core',
	#tag : 'Parametrized'
}

{ #category : 'history' }
ParametrizedTestCase class >> caseStatuses [

	^ caseStatuses ifNil: [ caseStatuses := Dictionary new ]
]

{ #category : 'history' }
ParametrizedTestCase class >> caseStatusesOf: aSelector [
	"Answer the status of each case of aSelector, in the order of my matrix: #passed, #failures, #errors or #notRun. It is empty when no case ran."

	^ self caseStatuses at: aSelector ifAbsent: [ #( ) ]
]

{ #category : 'history' }
ParametrizedTestCase class >> forgetStatusOf: aSelector [

	self caseStatuses removeKey: aSelector ifAbsent: [ ].
	super forgetStatusOf: aSelector
]

{ #category : 'private' }
ParametrizedTestCase class >> isAbstract [
	^ self name = #ParametrizedTestCase
]

{ #category : 'history' }
ParametrizedTestCase class >> recordStatus: aSymbol of: aTestCase [
	"If my matrix is empty (see testParameters), aTestCase has no parameters and runs once, as a normal test: there are no cases to remember."

	aTestCase parametersToUse ifEmpty: [ ^ super recordStatus: aSymbol of: aTestCase ].
	self rememberStatus: aSymbol ofCase: aTestCase.
	super recordStatus: (self worstStatusOf: aTestCase selector) of: aTestCase
]

{ #category : 'history' }
ParametrizedTestCase class >> rememberStatus: aSymbol ofCase: aTestCase [
	"When the number of cases changed, the old statuses are for other cases: start again."

	| statuses |
	statuses := self caseStatusesOf: aTestCase selector.
	statuses size = aTestCase numberOfCases ifFalse: [
		statuses := Array new: aTestCase numberOfCases withAll: #notRun.
		self caseStatuses at: aTestCase selector put: statuses ].
	statuses at: aTestCase caseIndex put: aSymbol
]

{ #category : 'history' }
ParametrizedTestCase class >> resetHistory [

	caseStatuses := nil.
	super resetHistory
]

{ #category : 'building suites' }
ParametrizedTestCase class >> suiteForSelector: aSymbol [

	| expandedMatrix suite |
	expandedMatrix := self testParameters expandMatrix.
	expandedMatrix ifEmpty: [ ^ super suiteForSelector: aSymbol ].

	suite := self suiteClass named: aSymbol.
	expandedMatrix withIndexDo: [ :expandedParameters :index |
		suite addTest: ((self selector: aSymbol)
			 parametersToUse: expandedParameters caseIndex: index of: expandedMatrix size;
			 yourself) ].
	^ suite
]

{ #category : 'building suites' }
ParametrizedTestCase class >> testParameters [
	"I'm the main hook to define configuration.
	See addCase and forSelector:addOptions: on ParametrizedTestMatrix."

	^ ParametrizedTestMatrix new
]

{ #category : 'history' }
ParametrizedTestCase class >> worstStatusOf: aSelector [
	"A method has an error if one of its cases has one, else it failed if one of its cases failed."

	| statuses |
	statuses := self caseStatusesOf: aSelector.
	^ #( #errors #failures #passed ) detect: [ :each | statuses includes: each ]
]

{ #category : 'history' }
ParametrizedTestCase >> caseIndex [
	"My position in the matrix of my class"

	^ caseIndex
]

{ #category : 'private' }
ParametrizedTestCase >> instanceVariablesToKeep [

	^ super instanceVariablesToKeep, #('testSelector' 'parametersToUse' 'caseIndex' 'numberOfCases')
]

{ #category : 'accessing' }
ParametrizedTestCase >> nameForReport [

	parametersToUse ifNil: [ ^ super nameForReport ].

	^ String streamContents: [ :s |
		s nextPutAll: self selector asString.
		parametersToUse printElementsOn: s ]
]

{ #category : 'history' }
ParametrizedTestCase >> numberOfCases [
	"The number of cases in the matrix of my class"

	^ numberOfCases
]

{ #category : 'accessing' }
ParametrizedTestCase >> parametersToUse [
	^ parametersToUse ifNil: [#()]
]

{ #category : 'accessing' }
ParametrizedTestCase >> parametersToUse: aCollection caseIndex: anIndex of: anInteger [

	parametersToUse := aCollection.
	caseIndex := anIndex.
	numberOfCases := anInteger
]

{ #category : 'printing' }
ParametrizedTestCase >> printOn: aStream [

	super printOn: aStream.
	parametersToUse ifNotNil: [ parametersToUse printElementsOn: aStream.]
]

{ #category : 'running' }
ParametrizedTestCase >> setUp [
	super setUp.
	self parametersToUse do: [ :aParameter | aParameter applyTo: self ]
]
