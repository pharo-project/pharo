Extension { #name : 'OCValueNode' }

{ #category : '*OpalCompiler-Core' }
OCValueNode >> evaluateForContext: aContext [
	"evaluate the AST taking variables from the context"

	^ OpalEvaluator new
		  context: aContext;
		  evaluate: self formattedCode
]

{ #category : '*OpalCompiler-Core' }
OCValueNode >> evaluateForReceiver: aReceiver [
	"evaluate the AST binding self to the receiver and taking its variables"

	^ OpalEvaluator new
		  receiver: aReceiver;
		  evaluate: self formattedCode
]
