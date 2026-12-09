"
I am for the commands that run tests to debug them.

With `debugSuite:named:`, a command gives me the suite, and I:
- ask the test runner to run it (see `NewTestRunner>>#debugSuite:`). A single test that fails opens a debugger, but several tests all run first;
- show the result;
- if several tests ran and some failed, let the user choose which one to debug. So there is never one debugger for each failure.
"
Trait {
	#name : 'TDebugTestsCommandSupport',
	#category : 'SystemCommands-SourceCodeCommands',
	#package : 'SystemCommands-SourceCodeCommands'
}

{ #category : 'execution' }
TDebugTestsCommandSupport >> chooseCaseFrom: testCases thenDo: aBlock [
	"The dialog does not block the browser. It calls its action before it closes, so wait until it is closed: a debugger stops the action, and the dialog would stay open."

	| dialog |
	dialog := self application newSelect.
	dialog
		title: 'Debug a failing case';
		message: 'Choose the case to debug:';
		items: testCases;
		display: [ :each | each printString ];
		onAccept: [ self application defer: [ aBlock value: dialog selectedItem ] ];
		openDialog
]

{ #category : 'execution' }
TDebugTestsCommandSupport >> debugSuite: aTestSuite named: aString [

	| runner |
	runner := NewTestRunner new.
	runner debugSuite: aTestSuite.

	self notifyUserAboutResults: runner result with: aString.
	runner casesToDebug ifNotEmpty: [ :testCases |
		self chooseCaseFrom: testCases thenDo: [ :testCase | runner debugCase: testCase ] ]
]

{ #category : 'execution' }
TDebugTestsCommandSupport >> notifyUserAboutResults: testResult with: message [

	GrowlMorph showTestResult: testResult with: message
]
