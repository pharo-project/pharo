Class {
	#name : 'EFInternalTest',
	#superclass : 'TestCase',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'tests' }
EFInternalTest >> testCurrentLineLength [
	
	| formatter |
	formatter := EFFormatter new.
	formatter writeString: 'abdef'.
	self assert: formatter currentLineLength equals: 'abdef' size.
	formatter newLines: 2.
	self assert: formatter currentLineLength equals: 0.
]

{ #category : 'tests' }
EFInternalTest >> testCurrentLineLengthWithCRLF [

	| formatter |
	formatter := EFFormatter new.
	formatter writeString: 'abdef' , String crlf , 'ef'.
	self assert: formatter currentLineLength equals: 'ef' size
]

{ #category : 'tests' }
EFInternalTest >> testCurrentLineLengthWithLF [

	| formatter |
	formatter := EFFormatter new.
	formatter writeString: 'abdef' , String lf , 'ef'.
	self assert: formatter currentLineLength equals: 'ef' size
]

{ #category : 'tests' }
EFInternalTest >> testCurrentLineLengthWithStringContainingCR [

	| formatter |
	formatter := EFFormatter new.
	formatter writeString: 'abdef' , String cr , 'ef'.
	self assert: formatter currentLineLength equals: 'ef' size
]

{ #category : 'tests' }
EFInternalTest >> testIsLineTooLongWithLF [

	| formatter |
	formatter := EFFormatter new.
	formatter installNewContext: (EFContext new maxLineLength: 10; yourself).
	self deny: (formatter isLineTooLongWithString: 'abc' , String lf , 'abcdefghijklmnop')
]

{ #category : 'tests' }
EFInternalTest >> testLineStartIsCorrectAfterIndent [
	
	| formatter |
	formatter := EFFormatter new.
	formatter numberOfSpacesInIndent: 5.
	formatter indent: 4.
	self assert: formatter indentString equals:   '	'.	
	formatter newLines: 3.
	self assert: formatter lineStart equals: 3
	"indeed the lineStart in the beginning of the last line."
]

{ #category : 'tests' }
EFInternalTest >> testLineStartIsCorrectAfterNewLines [
	
	| formatter |
	formatter := EFFormatter new.
	formatter newLines: 3.
	self assert: formatter lineStart equals: 3
]

{ #category : 'tests' }
EFInternalTest >> testLineStartIsInitializedToZero [
	
	| formatter |
	formatter := EFFormatter new.
	self assert: formatter lineStart equals: 0.
]

{ #category : 'tests' }
EFInternalTest >> testLineStartIsOkAfterWriteString [
	
	| formatter |
	formatter := EFFormatter new.
	self assert: formatter lineStart equals: 0.
	formatter writeString: 'abdef'.
	self assert: formatter lineStart equals: 0.
]

{ #category : 'tests' }
EFInternalTest >> testLineStartStringContainingCR [

	| formatter |
	formatter := EFFormatter new.
	formatter writeString: 'abdef' , String cr , 'ef'.
	self assert: formatter lineStart equals: 'abdef' size + 1
]

{ #category : 'tests' }
EFInternalTest >> testLineStartWithCRLF [

	| formatter |
	formatter := EFFormatter new.
	formatter writeString: 'abdef' , String crlf , 'ef'.
	self assert: formatter lineStart equals: 'abdef' size + 2
]

{ #category : 'tests' }
EFInternalTest >> testLineStartWithLF [

	| formatter |
	formatter := EFFormatter new.
	formatter writeString: 'abdef' , String lf , 'ef'.
	self assert: formatter lineStart equals: 'abdef' size + 1
]

{ #category : 'tests' }
EFInternalTest >> testResizeCommentIndentsAfterEachLineEnding [

	| formatter |
	formatter := EFFormatter new.
	formatter indent: 1.
	formatter resizeStringDependingOnWindowSizeFor: (OCCommentNode with: 'a' , String lf , 'b' , String crlf , 'c' at: 1).
	self assert: formatter codeStream contents equals: 'a' , String lf , formatter indentString , 'b' , String crlf , formatter indentString , 'c'
]

{ #category : 'tests' }
EFInternalTest >> testWillBeMultilineWithLF [

	| formatter |
	formatter := EFFormatter new.
	self assert: (formatter willBeMultiline: (OCParser parseExpression: '''' , 'abc' , String lf , 'def' , ''''))
]

{ #category : 'tests' }
EFInternalTest >> testWillBeMultilineWithoutLineEnding [

	| formatter |
	formatter := EFFormatter new.
	self deny: (formatter willBeMultiline: (OCParser parseExpression: '''abc'''))
]
