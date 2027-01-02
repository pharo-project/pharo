"
A DrTestsUITest is a test class for testing the behavior of DrTests-CommentsToTestsTest 
"
Class {
	#name : 'CommentsToTestsTest',
	#superclass : 'TestCase',
	#category : 'DrTests-CommentsToTests-Tests-Base',
	#package : 'DrTests-CommentsToTests-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
CommentsToTestsTest >> testCommentWithFailure [
	"(1+3)>>>5"

	| docComment commentTestCase |

	docComment := thisContext method ast pharoDocCommentNodes first.
	commentTestCase := CommentTestCase for: docComment.

	self should: [commentTestCase testIt] raise: TestFailure
]

{ #category : 'tests' }
CommentsToTestsTest >> testCommentWithSyntaxError [
	"(1+)>>>5"

	| docComment commentTestCase |

	docComment := thisContext method ast pharoDocCommentNodes first.
	commentTestCase := CommentTestCase for: docComment.

	self should: [commentTestCase testIt] raise: OCCodeError
]

{ #category : 'tests' }
CommentsToTestsTest >> testConfigurationDoesNotMutateItemsAndPluginUnsubscribesFromSuite [

	| items pkg config suite plugin |
	items := OrderedCollection with: self class.
	pkg := self class package.
	config := DTCommentTestConfiguration items: items packages: { pkg }.
	suite := config asTestSuite.
	self assert: suite tests isNotEmpty.
	self assertCollection: items asArray equals: { self class }.
	self assert: (DTCommentTestConfiguration items: { self class } packages: { pkg }) asTestSuite tests isNotEmpty.

	plugin := DTCommentToTestPlugin new.
	plugin runSuite: TestSuite new withResult: TestResult new.
	suite := TestSuite new.
	plugin runSuite: suite withResult: TestResult new.
	self assert: suite testSuiteAnnouncer numberOfSubscriptions equals: 0
]

{ #category : 'tests' }
CommentsToTestsTest >> testErrorComment [
	"(1+3)+6/0>>>4"

	| docComment commentTestCase |

	docComment := thisContext method ast pharoDocCommentNodes first.
	commentTestCase := CommentTestCase for: docComment.

	self should: [commentTestCase testIt] raise: Error
]

{ #category : 'tests' }
CommentsToTestsTest >> testSimpleComment [
	"(1+3)>>>4"

	| docComment commentTestCase value |

	docComment := thisContext method ast pharoDocCommentNodes first.
	commentTestCase := CommentTestCase for: docComment.
	value := commentTestCase evaluate.

	self
		assert: value key
		equals: value value
]
