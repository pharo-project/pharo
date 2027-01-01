"
I am a snapshot operation that fails as the snapshot primitive does when it cannot write the image file, without writing it.
"
Class {
	#name : 'TestFailingSnapshotOperation',
	#superclass : 'SnapshotOperation',
	#category : 'System-SessionManager-Tests',
	#package : 'System-SessionManager-Tests'
}

{ #category : 'private - operations' }
TestFailingSnapshotOperation >> doSnapshot [
	"Fail as the snapshot primitive does when it cannot write the image file, without writing it."

	self handleSnapshotError: nil
]
