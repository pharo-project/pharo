Extension { #name : 'Context' }

{ #category : '*System-Interpreter' }
Context >> step [
	"Simulate the execution of the receiver's next bytecode. Answer the
	context that would be the active context after this bytecode."
	<reflection: 'Stack Manipulation - Controlling the stack'>
	| stream result |
	stream := InstructionStream on: method pc: pc.
	result := stream interpretNextInstructionFor: self.
	^ result
]
