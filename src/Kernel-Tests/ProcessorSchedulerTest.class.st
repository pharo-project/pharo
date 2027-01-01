"
SUnit tests for ProcessorScheduler priority resizing and inter-priority rescheduling.
"
Class {
	#name : 'ProcessorSchedulerTest',
	#superclass : 'TestCase',
	#category : 'Kernel-Tests-Processes',
	#package : 'Kernel-Tests',
	#tag : 'Processes'
}

{ #category : 'tests' }
ProcessorSchedulerTest >> testHighestPriorityGrowPreservesListsAndShrinkChecksLiveProcesses [

	| savedLists originalHighest originalTopList highProcess |
	savedLists := (Processor instVarNamed: 'quiescentProcessLists') copy.
	originalHighest := savedLists size.
	originalTopList := savedLists at: originalHighest.
	[
		Processor highestPriority: originalHighest + 2.
		self assert: Processor highestPriority equals: originalHighest + 2.
		self
			assert: ((Processor instVarNamed: 'quiescentProcessLists') at: originalHighest)
			identicalTo: originalTopList.

		highProcess := [ (Delay forSeconds: 10) wait ] newProcess.
		highProcess instVarNamed: 'priority' put: originalHighest + 1.
		self
			should: [ Processor highestPriority: originalHighest ]
			raise: Error.
		highProcess terminate.

		Processor highestPriority: originalHighest.
		self assert: Processor highestPriority equals: originalHighest.
		self
			assert: ((Processor instVarNamed: 'quiescentProcessLists') at: originalHighest)
			identicalTo: originalTopList ]
		ensure: [
			highProcess ifNotNil: [ highProcess terminate ].
			Processor instVarNamed: 'quiescentProcessLists' put: savedLists ]
]

{ #category : 'tests' }
ProcessorSchedulerTest >> testLoweringActiveProcessPriorityKeepsProcessReadyAndHonorsSuspend [

	| basePriority observedReady observedSuspended ranAfterSuspend done worker observer |
	basePriority := Processor activePriority.
	observedReady := false.
	observedSuspended := true.
	ranAfterSuspend := false.
	done := Semaphore new.

	observer := [
		observedReady := worker isReady.
		observedSuspended := worker isSuspended.
		worker suspend.
		done signal ] newProcess.
	observer priority: basePriority - 2.

	worker := [
		observer resume.
		Processor activeProcess priority: basePriority - 3.
		ranAfterSuspend := true ] newProcess.
	worker priority: basePriority - 1.

	[
		worker resume.
		self deny: (done waitTimeoutMilliseconds: 300).
		(Delay forMilliseconds: 20) wait.
		self assert: observedReady.
		self deny: observedSuspended.
		self assert: worker isSuspended.
		self deny: ranAfterSuspend ]
		ensure: [
			observer ifNotNil: [ observer terminate ].
			worker ifNotNil: [ worker terminate ] ]
]
