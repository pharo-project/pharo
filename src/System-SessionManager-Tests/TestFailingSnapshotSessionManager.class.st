"
I am a session manager whose snapshots fail as they do when the image file cannot be written, without writing it.
"
Class {
	#name : 'TestFailingSnapshotSessionManager',
	#superclass : 'SessionManager',
	#category : 'System-SessionManager-Tests',
	#package : 'System-SessionManager-Tests'
}

{ #category : 'snapshot and quit' }
TestFailingSnapshotSessionManager >> launchSnapshot: save andQuit: quit [

	^ (TestFailingSnapshotOperation save: save andQuit: quit withSessionManager: self)
		  performSnapshot;
		  yourself
]
