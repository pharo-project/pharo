"
SUnit tests for weak announcements
"
Class {
	#name : 'WeakAnnouncerTest',
	#superclass : 'AnnouncerTest',
	#category : 'Announcements-Core-Tests-Tests',
	#package : 'Announcements-Core-Tests',
	#tag : 'Tests'
}

{ #category : 'benchmarks' }
WeakAnnouncerTest >> benchManyWeakGuys [

	| object ann time |

	object := Object new.
	ann := Announcer new.

	50000 timesRepeat: [ (ann weak when: Announcement send: #value to: object) ].

	self assert: ann numberOfSubscriptions equals: 50000.

	Smalltalk garbageCollect.

	time := [object := nil.
		Smalltalk garbageCollect.
		 ] millisecondsToRun.

	self assert: ann numberOfSubscriptions equals: 0.
	^ time
]

{ #category : 'utilities' }
WeakAnnouncerTest >> longTestCase [

	self timeLimit: 60 seconds
]

{ #category : 'tests' }
WeakAnnouncerTest >> testNoDeadWeakSubscriptions [
	self longTestCase.
	"we skip this on the ci as it impact all other ci checks, open issue https://github.com/pharo-project/pharo/issues/2471"
	self skipOnPharoCITestingEnvironment.

	5 timesRepeat: [ Smalltalk garbageCollect ].

	self assertEmpty: (WeakAnnouncementSubscription allInstances select: [ :sub | sub subscriber isNil ]).

	self assertEmpty: (WeakAnnouncementSubscription allInstances select: [ :sub | sub subscriber isNil ])
]

{ #category : 'tests' }
WeakAnnouncerTest >> testNoWeakBlock [
	"There is no such thing as a weak block, these things never go away."

	<expectedFailure>

	| counter |

	self longTestCase.

	counter := 0.

	(announcer when: AnnouncementMockA do: [ :ann | counter := counter + 1 ] for: self) makeWeak.

	Smalltalk garbageCollect.
	announcer announce: AnnouncementMockA.
	self assert: counter equals: 1.

	Smalltalk garbageCollect.
	announcer announce: AnnouncementMockA.
	self assert: counter equals: 2
]

{ #category : 'tests' }
WeakAnnouncerTest >> testWeakDoubleAnnouncer [

	| a1 a2 o |

	self longTestCase.

	a1 := Announcer new.
	a2 := Announcer new.

	o := Object new.

	self
	assert: a1 subscriptions numberOfSubscriptions isZero;
	assert: a2 subscriptions numberOfSubscriptions isZero.

	a1 weak when: Announcement send: #abcdef to: o.
	a2 weak when: Announcement send: #abcdef to: o.

	self
	assert: a1 subscriptions numberOfSubscriptions equals: 1;
	assert: a2 subscriptions numberOfSubscriptions equals: 1.

	3 timesRepeat: [ Smalltalk garbageCollect ].

	self
	assert: a1 subscriptions numberOfSubscriptions equals: 1;
	assert: a2 subscriptions numberOfSubscriptions equals: 1.

	o := nil.

	3 timesRepeat: [ Smalltalk garbageCollect ].

	self
	assert: a1 subscriptions numberOfSubscriptions isZero;
	assert: a2 subscriptions numberOfSubscriptions isZero
]

{ #category : 'tests' }
WeakAnnouncerTest >> testWeakObject [
	| counter collector forwarder |

	self longTestCase.

	counter := 0.
	collector := [ counter := counter + 1 ].
	forwarder := MessageSend receiver: collector selector: #value.
	(announcer when: AnnouncementMockA send: #value to: forwarder) makeWeak.

	" shouldn't go away, we are still holding a reference to 'forwarder': "
	Smalltalk garbageCollect.
	announcer announce: AnnouncementMockA.
	self assert: counter equals: 1.

	" should go away as we let the only reference to 'forwarder' go: "
	forwarder := nil.
	Smalltalk garbageCollect.
	announcer announce: AnnouncementMockA.
	self assert: counter equals: 1
]

{ #category : 'tests' }
WeakAnnouncerTest >> testWeakSubscription [
	| obj subscription |
	self longTestCase.

	obj := Object new.

	subscription := (announcer when: AnnouncementMockA send: #value to: obj) makeWeak.

	self assert: obj identicalTo: subscription subscriber
]

{ #category : 'tests' }
WeakAnnouncerTest >> testWeakSubscriptionPartialUnsubscribeDoesNotOrphanSiblings [

	| otherAnnouncer subscriber subA subB subStrong |
	otherAnnouncer := Announcer new.
	subscriber := Object new.

	subA := announcer weak when: AnnouncementMockA send: #yourself to: subscriber.
	subB := announcer weak when: AnnouncementMockB send: #yourself to: subscriber.
	otherAnnouncer weak when: AnnouncementMockA send: #yourself to: subscriber.
	subStrong := announcer weak when: AnnouncementMockC send: #yourself to: subscriber.

	subStrong makeStrong.
	self assert: subStrong class identicalTo: AnnouncementSubscription.
	announcer removeSubscription: subStrong.

	otherAnnouncer unsubscribe: subscriber.
	announcer removeSubscription: subB.
	announcer removeSubscription: subB.

	self assert: announcer numberOfSubscriptions equals: 1.
	self assert: subA subscriber identicalTo: subscriber.

	subB := nil.
	subStrong := nil.
	subA := nil.
	subscriber := nil.
	3 timesRepeat: [ SmalltalkImage current garbageCollect ].

	self assert: announcer numberOfSubscriptions equals: 0.
	self assert: otherAnnouncer numberOfSubscriptions equals: 0
]

{ #category : 'tests' }
WeakAnnouncerTest >> testWeakSubscriptionResetAndDetachedMakeWeakCleanUpFinalizers [

	| localAnnouncer subscriber detached weakDetached removedStrong |
	localAnnouncer := Announcer new.
	subscriber := Object new.
	localAnnouncer weak when: AnnouncementMockA send: #yourself to: subscriber.
	self assert: (FinalizationRegistry default includes: subscriber).

	localAnnouncer subscriptions reset.
	self deny: (FinalizationRegistry default includes: subscriber).

	detached := AnnouncementSubscription new
		action: (MessageSend receiver: subscriber selector: #yourself);
		subscriber: subscriber;
		announcementClass: AnnouncementMockA;
		yourself.
	weakDetached := detached makeWeak.
	self assert: weakDetached class identicalTo: WeakAnnouncementSubscription.
	self assert: (FinalizationRegistry default includes: subscriber).
	weakDetached unregister.
	self deny: (FinalizationRegistry default includes: subscriber).

	removedStrong := localAnnouncer when: AnnouncementMockA send: #yourself to: subscriber.
	localAnnouncer removeSubscription: removedStrong.
	self should: [ removedStrong makeWeak ] raise: NotFound.
	self deny: (FinalizationRegistry default includes: subscriber)
]
