Class {
	#name : 'RBClassTest',
	#superclass : 'RBRefactoringBrowserTest',
	#instVars : [
		'rbNamespace',
		'newClass',
		'abstractTransformationClass',
		'refactoringClass',
		'objectClass'
	],
	#category : 'Refactoring-Core-Tests-Model',
	#package : 'Refactoring-Core-Tests',
	#tag : 'Model'
}

{ #category : 'running' }
RBClassTest >> setUp [

	super setUp.
	rbNamespace := RBNamespace onEnvironment: (RBClassEnvironment classes: {
				                Behavior.
				                Class.
				                ClassDescription.
				                MyClassB.
				                Object.
				                Object.
				                Object class.
				                ProtoObject class.
				                ReAbstractTransformation.
				                ReAbstractTransformation.
				                RBClassRefactoring.
				                ReRefactoring.
				                RBSharedPoolForTestData.
				                RBRefactoringTestTrait.
				                RBRefactoringTestTraitUser }).
	abstractTransformationClass := rbNamespace classNamed: #ReAbstractTransformation.
	objectClass := rbNamespace classNamed: #Object.
	refactoringClass := rbNamespace classNamed: #RBClassRefactoring.
	rbNamespace defineClass: [ :aBuilder |
			aBuilder
				name: #SomeClassName;
				superclass: Object;
				slots: { #instanceVariable1. #instanceVariable2 };
				sharedVariables: { #ClassVariable1 };
				sharedPools: { #RBSharedPoolForTestData };
				package: #'Refactory-Testing' ].
	newClass := rbNamespace classNamed: #SomeClassName
]

{ #category : 'tests - definition' }
RBClassTest >> testBindingOf [

	| root sub |
	rbNamespace := RBNamespace onEnvironment: 	(RBClassEnvironment classes: {Delay . DelayWaitTimeout }).
	root := rbNamespace classNamed: #Delay.
	sub := rbNamespace classNamed: #DelayWaitTimeout.
	
	self assert: (root bindingOf: #Scheduler) equals: (Delay bindingOf: #Scheduler).
	self assert: (sub bindingOf: #Scheduler) equals: (DelayWaitTimeout bindingOf: #Scheduler).
	
	self assert: (root classSide bindingOf: #Scheduler) equals: (Delay class bindingOf: #Scheduler).
	self assert: (sub classSide bindingOf: #Scheduler) equals: (DelayWaitTimeout class bindingOf: #Scheduler).
]

{ #category : 'tests - navigation' }
RBClassTest >> testClassSide [

	| meta |
	meta := abstractTransformationClass classSide.
	self assert: meta isMeta.
	self assert: meta instanceSide equals: abstractTransformationClass.
	self deny: abstractTransformationClass isMeta.
]

{ #category : 'tests' }
RBClassTest >> testClassVariablesHoldNoValue [
	"The model holds the definitions of the class variables. Their values stay with the variables it copied, even with a variable whose copies share its storage, as the copies of a weak one do"

	| value variable |
	value := Object new.
	variable := ReChangeMockIndirectClassVariable named: #Cache.
	variable installingIn: nil.
	variable write: value.
	rbNamespace defineClass: [ :aBuilder |
		aBuilder
			name: #RBClassWithAValuedVariable;
			superclass: Object;
			sharedVariables: { variable };
			package: #'Refactory-Testing' ].

	self assert: (rbNamespace classNamed: #RBClassWithAValuedVariable) classVariables first value isNil.
	self assert: variable read identicalTo: value
]

{ #category : 'tests - definition' }
RBClassTest >> testDefinesClassVariable [

	self deny:
		(abstractTransformationClass definesClassVariable: #ClassVariable1).
	self assert: (abstractTransformationClass definesClassVariable:
			 self abstractTransformationClassVariable).
	self assert: (newClass definesClassVariable: #ClassVariable1).
	self deny: (refactoringClass definesClassVariable: #ClassVariable1).
	self assert: (refactoringClass definesClassVariable:
			 self abstractTransformationClassVariable)
]

{ #category : 'tests - definition' }
RBClassTest >> testDefinesInstanceVariable [
	self deny: (abstractTransformationClass definesInstanceVariable: 'instanceVariable1').
	self assert: (newClass definesInstanceVariable: 'instanceVariable1').
	self deny: (refactoringClass definesInstanceVariable: 'instanceVariable1').
	self assert: (refactoringClass definesInstanceVariable: 'className').
]

{ #category : 'tests - definition' }
RBClassTest >> testDefinesMethod [
	self assert: (abstractTransformationClass definesMethod: #printString).
	self assert: (newClass definesMethod: #printString).
	self assert: (refactoringClass definesMethod: #printString)
]

{ #category : 'tests - definition' }
RBClassTest >> testDefinesPoolDictionary [
	self deny: (abstractTransformationClass definesPoolDictionary: #OpcodePool).
	self assert: (newClass definesPoolDictionary: #RBSharedPoolForTestData).
	self deny: (refactoringClass definesPoolDictionary: #OpcodePool).
	self assert: ((RBNamespace new classNamed: #RBDummyLintRuleTest)
				definesPoolDictionary: #RBSharedPoolForTestData)
]

{ #category : 'tests - definition' }
RBClassTest >> testDefinesSharedVariable2 [

	| root sub |
	rbNamespace := RBNamespace onEnvironment: 	(RBClassEnvironment classes: {MyClassARoot . MySubAccessingSuperclassState }).
		
	root := rbNamespace classNamed: #MyClassARoot.
	sub := rbNamespace classNamed: #MySubAccessingSuperclassState.
	self assert: (root subclasses includes: sub).
	self assert: (root definesClassVariable: #Shared2).
	
	"a subclass is considered defining a variable even if it is defined by the superclass."
	self assert: (sub definesClassVariable: #Shared2).
]

{ #category : 'tests - definition' }
RBClassTest >> testDefinesTraitMethod [
	| user trait |
	user := rbNamespace classNamed: #RBRefactoringTestTraitUser.
	self assert: (user definesMethod: #c3).
	self assert: (user definesMethod: #c).
	self assert: (user definesMethod: #c2).
	self assert: (user methodFor: #c2) modelClass ~= user.
	self assert: (user methodFor: #c) modelClass ~= user.
	self assert: (user methodFor: #c3) isNil. "we use nil to represent alias"
	trait := rbNamespace classNamed: #RBRefactoringTestTrait.
	self assert: (user methodFor: #c2) modelClass equals: trait.
	self assert: (user methodFor: #c) modelClass equals: trait
]

{ #category : 'tests - definition' }
RBClassTest >> testDirectlyDefinesSharedVariable [

	| root sub |
	rbNamespace := RBNamespace onEnvironment: 	(RBClassEnvironment classes: {MyClassARoot . MySubAccessingSuperclassState }).
		
	root := rbNamespace classNamed: #MyClassARoot.
	sub := rbNamespace classNamed: #MySubAccessingSuperclassState.
	self assert: (root subclasses includes: sub).
	self assert: (root directlyDefinesClassVariable: #Shared2).
	
	self assert: (sub definesClassVariable: #Shared2).
	self deny: (sub directlyDefinesClassVariable: #Shared2).
]

{ #category : 'tests - definition' }
RBClassTest >> testDirectlyDefinesSharedVariable2 [

	| root sub |
	rbNamespace := RBNamespace onEnvironment: 	(RBClassEnvironment classes: {MyClassARoot . MySubAccessingSuperclassState }).
		
	root := rbNamespace classNamed: #MyClassARoot.
	sub := rbNamespace classNamed: #MySubAccessingSuperclassState.
	self assert: (root subclasses includes: sub).
	self assert: (root definesClassVariable: #Shared2).
	
	"a subclass is considered defining a variable even if it is defined by the superclass."
	self assert: (sub definesClassVariable: #Shared2).
]

{ #category : 'tests - methods' }
RBClassTest >> testHierarchy [
	| meta |
	meta := objectClass classSide.
	self assert: (objectClass withAllSubclasses includes: meta).
	self assert: (meta withAllSuperclasses includes: objectClass)
]

{ #category : 'tests - navigation' }
RBClassTest >> testIsEmptyClass [
	
	self deny: abstractTransformationClass isEmptyClass.
	self assert: (rbNamespace classNamed: #MyClassB) isEmptyClass
]

{ #category : 'tests - navigation' }
RBClassTest >> testIsInstanceSide [

	self deny: abstractTransformationClass instanceSide isMeta.
	self assert: abstractTransformationClass classSide isMeta.
	self deny: abstractTransformationClass classSide instanceSide isMeta.
	
]

{ #category : 'tests - navigation' }
RBClassTest >> testIsManifest [

	| pmNamespace packageManifestClass |

	pmNamespace := RBNamespace new.
	pmNamespace defineClass: [ :aBuilder |
		aBuilder
			name: #PackageManifestForRBClassTest;
			superclass: PackageManifest ;
			package: #'Refactory-Testing' ].
	packageManifestClass := pmNamespace classNamed: #PackageManifestForRBClassTest.

	self assert: packageManifestClass isManifest.
]

{ #category : 'tests - navigation' }
RBClassTest >> testIsManifestTransformationClass [

	self 
		deny: abstractTransformationClass classSide isManifest
		description: 'It tests that a transformation class is not manifest'.
	self 
		deny: abstractTransformationClass isManifest
		description: 'It tests that a transformation is not manifest'.		
]

{ #category : 'tests - navigation' }
RBClassTest >> testIsManifestWhenSuperclassIsUndefined [

	| pmNamespace packageManifestClass |

	pmNamespace := RBNamespace new.
	pmNamespace defineClass: [ :aBuilder |
		aBuilder
			name: #PackageManifestForRBClassTest;
			superclass: nil ;
			package: #'Refactory-Testing' ].
	packageManifestClass := pmNamespace classNamed: #PackageManifestForRBClassTest.
	
	self deny: packageManifestClass isManifest.
]

{ #category : 'tests - navigation' }
RBClassTest >> testIsMeta [

	self assert: abstractTransformationClass classSide isMeta.
	self deny: abstractTransformationClass isMeta
]

{ #category : 'tests' }
RBClassTest >> testObjectIsNotAbstract [
	self deny: objectClass isAbstract.
	self deny: objectClass classSide isAbstract
]

{ #category : 'tests - methods' }
RBClassTest >> testParseTreeForSelectorOnUnparseableMethodReturnsNil [

	newClass compile: 'broken ^ 1 +' classified: #accessing.
	self assert: (newClass parseTreeForSelector: #broken) isNil
]

{ #category : 'tests - methods' }
RBClassTest >> testParseTreeResolvesModelAndExistingVariables [

	| tree statements metaTree |
	newClass
		compile: 'sample super initialize. ^ { self. instanceVariable1. ClassVariable1. Object yourself }'
		classified: #accessing.
	tree := (newClass methodFor: #sample) parseTree.
	self assert: (tree superMessages includes: #initialize).
	statements := tree body statements second value statements.
	self assert: statements first variable isSelfVariable.
	self assert: statements second variable isInstanceVariable.
	self assert: statements third variable isClassVariable.
	self assert: statements fourth receiver variable isGlobalVariable.

	statements := (newClass parseTreeForSelector: #sample) body statements second value statements.
	self assert: statements second variable isInstanceVariable.
	self assert: statements third variable isClassVariable.

	newClass classSide
		compile: 'sampleClassSide ^ ClassVariable1 yourself'
		classified: #accessing.
	metaTree := (newClass classSide methodFor: #sampleClassSide) parseTree.
	self assert: metaTree body statements first value receiver variable isClassVariable
]

{ #category : 'tests' }
RBClassTest >> testRenameClassVariableKeepsItsKind [

	| class variable |
	rbNamespace defineClass: [ :aBuilder |
		aBuilder
			name: #RBClassWithAKindOfVariable;
			superclass: Object;
			sharedVariables: { (ReChangeMockClassVariable named: #Foo tag: 5) };
			package: #'Refactory-Testing' ].
	class := rbNamespace classNamed: #RBClassWithAKindOfVariable.

	class renameClassVariable: #Foo to: #Bar around: [  ].

	variable := class classVariables first.
	self assert: variable name equals: #Bar.
	self assert: variable class equals: ReChangeMockClassVariable.
	self assert: variable tag equals: 5
]

{ #category : 'tests - defining methods' }
RBClassTest >> testWhichClassIncludesSelectorDefinedInTheClass [

	self
		assert: (objectClass whichClassIncludesSelector: #'~~>')
		equals: objectClass
]

{ #category : 'tests - defining methods' }
RBClassTest >> testWhichClassIncludesSelectorDoNotFind [

	self
		assert: (abstractTransformationClass whichClassIncludesSelector: #doesNotExistAtAll)
		equals: nil
]

{ #category : 'tests - defining methods' }
RBClassTest >> testWhichClassIncludesSelectorDoesNotExist [

	self
		assert: (abstractTransformationClass whichClassIncludesSelector: #doesNotExistAtAll)
		equals: nil
]

{ #category : 'tests - defining methods' }
RBClassTest >> testWhichClassIncludesSelectorGoingUp [

	self
		assert:
			((rbNamespace classNamed: #Object) whichClassIncludesSelector:
				 #'~~>')
		equals: objectClass
]

{ #category : 'tests - defining methods' }
RBClassTest >> testWhichClassIncludesSelectorGoingUpAndDoNotFind [

	self
		assert:
			((rbNamespace classNamed: #Object) whichClassIncludesSelector:
				 #doesNotExistAtAll)
		equals: nil
]

{ #category : 'tests - definition' }
RBClassTest >> testWhichMethodsReferToClassVariable [

	| root sub |
	rbNamespace := RBNamespace onEnvironment: 	(RBClassEnvironment classes: {MyClassARoot . MySubAccessingSuperclassState }).
		
	root := rbNamespace classNamed: #MyClassARoot.
	sub := rbNamespace classNamed: #MySubAccessingSuperclassState.
	
	self assert: (root whichMethodsReferToSharedVariable:  #Shared1) isNotEmpty.
	self assert: (sub whichMethodsReferToSharedVariable: #Shared1) isNotEmpty.
	
	self assert: (root classSide whichMethodsReferToSharedVariable: #Shared1) isNotEmpty.
	self assert: (sub classSide whichMethodsReferToSharedVariable: #Shared1) isEmpty.
	self assert: (sub classSide whichMethodsReferToSharedVariable: #Shared2) isNotEmpty.
	
]

{ #category : 'tests - definition' }
RBClassTest >> testWhichSelectorsReferToClassVariable [

	| root sub |
	rbNamespace := RBNamespace onEnvironment: 	(RBClassEnvironment classes: {MyClassARoot . MySubAccessingSuperclassState }).
		
	root := rbNamespace classNamed: #MyClassARoot.
	sub := rbNamespace classNamed: #MySubAccessingSuperclassState.
	
	self assert: (root whichSelectorsReferToSharedVariable:  #Shared1) isNotEmpty.
	self assert: (sub whichSelectorsReferToSharedVariable: #Shared1) isNotEmpty.
	
	self assert: (root classSide whichSelectorsReferToSharedVariable: #Shared1) isNotEmpty.
	self assert: (sub classSide whichSelectorsReferToSharedVariable: #Shared1) isEmpty.
	self assert: (sub classSide whichSelectorsReferToSharedVariable: #Shared2) isNotEmpty.
	
]
