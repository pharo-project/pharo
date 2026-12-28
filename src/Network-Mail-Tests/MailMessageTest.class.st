"
SUnit tests for MailMessage
"
Class {
	#name : 'MailMessageTest',
	#superclass : 'TestCase',
	#category : 'Network-Mail-Tests',
	#package : 'Network-Mail-Tests'
}

{ #category : 'helpers' }
MailMessageTest >> read: lines [

	^ MailMessage fromRfc822: (String cr join: lines)
]

{ #category : 'tests' }
MailMessageTest >> testAttachment [
	"Test if the attachment of a file to a mail works.
		Create a file and attach it to a MailMessage. After that, delete the file.
		Compare both mail texts but remove the CelesteAttachment string before because this is a random string."

	| theMailMessage theResultMailText theFilename |
	theMailMessage := MailMessage empty
		addAlternativePart: 'This is plain text.' contentType: 'text/plain';
		addAlternativePart: '<html><head></head><body>This is html text</body></html>'
			contentType: 'text/html';
		yourself.
	theFilename := 'testfile.txt'.
	(File named: theFilename)
		writeStreamDo: [ :stream |
			stream
				nextPutAll: 'This is the text of the mail attachment to be generated' ].
	theMailMessage
		addAttachmentFrom: (File named: theFilename) openForWrite
		withName: theFilename.
	theMailMessage setField: 'from' toString: 'test@test.de'.
	theMailMessage regenerateBodyFromParts.
	theResultMailText := theMailMessage text.
	File deleteFile: theFilename.
	self
		assert:
			((theResultMailText findTokens: '--==')
				reject: [ :each | 'CelesteAttachment*' match: each ])
		equals:
			(('Mime-version: 1.0
From: test@test.de
Content-type: multipart/alternative;boundary="==CelesteAttachment57344=="



--==CelesteAttachment57344==
Content-type: text/plain

This is plain text.
--==CelesteAttachment57344==
Content-type: text/html

<html><head></head><body>This is html text</body></html>
--==CelesteAttachment57344==
Content-transfer-encoding: base64
Content-disposition: attachment;filename="testfile.txt"
Content-type: application/octet-stream

VGhpcyBpcyB0aGUgdGV4dCBvZiB0aGUgbWFpbCBhdHRhY2htZW50IHRvIGJlIGdlbmVyYXRl
ZA==
--==CelesteAttachment57344==--
' findTokens: '--==')
				reject: [ :each | 'CelesteAttachment*' match: each ])
]

{ #category : 'tests' }
MailMessageTest >> testCreateFromString [

	| text message |
	text :=
'Date: Tue, 20 Feb 2001 13:52:53 +0300
From: mdr@scn.rg (Me Ru)
Subject: RE: Windows 2000 on your laptop
To: "Greg Y" <to1@mail.com>
cc: cc1@scn.org, cc1also@test.org
To: to2@no.scn.org, to2also@op.org
cc: cc2@scn.org

Hmmm... Good.  I will try to swap my German copy for something in
English, and then do the deed.  Oh, and expand my RAM to 128 first.

Mike
'.

	message := MailMessage fromRfc822: text.

	self
		assert: message text equals: text;
		assert: message subject equals: 'RE: Windows 2000 on your laptop';
		assert: message from equals: 'mdr@scn.rg (Me Ru)';
		assert: message date equals: '2/20/01';
		assert: message time equals: 667133573;
		assert: message to equals: '"Greg Y" <to1@mail.com>, to2@no.scn.org, to2also@op.org';
		assert: message cc equals: 'cc1@scn.org, cc1also@test.org, cc2@scn.org'
]

{ #category : 'tests' }
MailMessageTest >> testMultiPartAlternative [
	| m txt html  part1 part2 |

	txt := 'This is plain text.'.
	html :=  '<html><head></head><body>This is html.</body></html>'.

	m := MailMessage empty
	 		addAlternativePart: txt contentType: 'text/plain';
	 		addAlternativePart: html contentType: 'text/html';
			yourself.

	self
		assert: ((m fields at: 'content-type') at: 1) mainValue asLowercase equals: 'multipart/alternative';
		assert: m parts size equals: 2.

	part1 := m parts at: 1.
	part2 := m parts at: 2.

	self
		assert: ((part1 fields at: 'content-type') at: 1) mainValue asLowercase equals: 'text/plain';
		assert: part1 body content equals: txt.

	self
		assert: ((part2 fields at: 'content-type') at: 1) mainValue asLowercase equals: 'text/html';
		assert: part2 body content equals: html
]

{ #category : 'tests' }
MailMessageTest >> testMultiPartMixed [
	| m txt html  part1 part2 |

	txt := 'This is plain text.'.
	html :=  '<html><head></head><body>This is html.</body></html>'.

	m := MailMessage empty
			addMixedPart: txt contentType: 'text/plain';
			addMixedPart: html contentType: 'text/html';
			yourself.

	self
		assert: ((m fields at: 'content-type') at: 1) mainValue asLowercase equals: 'multipart/mixed';
		assert: m parts size equals: 2.

	part1 := m parts at: 1.
	part2 := m parts at: 2.

	self
		assert: ((part1 fields at: 'content-type') at: 1) mainValue asLowercase equals: 'text/plain';
		assert: part1 body content equals: txt.

	self
		assert: ((part2 fields at: 'content-type') at: 1) mainValue asLowercase equals: 'text/html';
		assert: part2 body content equals: html
]

{ #category : 'tests' }
MailMessageTest >> testReadAlternativeCutBeforeItsParts [

	| message |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' '' 'One'
		'--XX' 'Content-Type: multipart/alternative; boundary="YY"' '' 'Introduction' ).

	self assert: message bodyTextFormatted asString equals: (String cr join: #( 'One' 'Introduction' '' ))
]

{ #category : 'tests' }
MailMessageTest >> testReadAttachment [

	| message attachment |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' 'Content-Type: text/plain' '' 'See the file.'
		'--XX' 'Content-Type: application/octet-stream' 'Content-Transfer-Encoding: base64'
		'Content-Disposition: attachment; filename="bytes.bin"' '' 'AAEC' '/f7/'
		'--XX--' ).

	self assert: message parts size equals: 2.
	attachment := message parts second.
	self
		assert: attachment name equals: 'bytes.bin';
		assert: attachment body contentType equals: 'application/octet-stream';
		assert: attachment body content asByteArray equals: #[ 0 1 2 253 254 255 ];
		assert: message bodyTextFormatted asString equals: (String cr join: #( 'See the file.' '' '[bytes.bin]' ))
]

{ #category : 'tests' }
MailMessageTest >> testReadAttachmentWithoutContent [
	"The last header of the part is on two lines, and nothing follows it"

	| message |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' 'Content-Type: application/octet-stream;' ' name="empty.bin"' '' '--XX--' ).

	self assert: message parts size equals: 1.
	self
		assert: message parts first name equals: 'empty.bin';
		assertEmpty: message parts first body content
]

{ #category : 'tests' }
MailMessageTest >> testReadCutMessage [

	| lines message |
	lines := #( 'Content-Type: multipart/mixed; boundary="XX"' '' 'Introduction'
		'--XX' '' 'One'
		'--XX' '' 'Two' ).

	message := self read: lines.
	self
		assert: (message parts collect: [ :part | part bodyText ]) asArray
		equals: { ('One' , String cr). ('Two' , String cr) }.

	message := self read: (lines first: 3).
	self assertEmpty: message parts
]

{ #category : 'tests' }
MailMessageTest >> testReadForwardedMessage [

	| message |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' 'Content-Type: message/rfc822' '' 'Subject: Hello' '' 'How are you?'
		'--XX--' ).

	self
		assert: message bodyTextFormatted asString
		equals: (String cr join: #( 'Subject: Hello' '' 'How are you?' '' ))
]

{ #category : 'tests' }
MailMessageTest >> testReadForwardedMessageCutInSubject [

	| message |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' '' 'One'
		'--XX' 'Content-Type: message/rfc822' '' 'Subject: =?UTF-8?B?w6' ).

	self
		assert: message bodyTextFormatted asString
		equals: (String cr join: #( 'One' 'Subject: =?UTF-8?B?w6' '' '' ))
]

{ #category : 'tests' }
MailMessageTest >> testReadMessageCutInContentType [

	| message |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' 'Content-Type: text/html' '' '<p>One</p>'
		'--XX' 'Content-Type: applica' ).

	self
		assert: (message parts collect: [ :part | part body contentType ]) asArray equals: #( 'text/html' 'text/plain' );
		assert: message parts first bodyText equals: '<p>One</p>' , String cr
]

{ #category : 'tests' }
MailMessageTest >> testReadMessageCutInQuotedPrintable [

	| message |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' '' 'One'
		'--XX' 'Content-Transfer-Encoding: quoted-printable' '' 'Tw=6F=0' ).

	self
		assert: (message parts collect: [ :part | part bodyText trimRight ]) asArray
		equals: #( 'One' 'Two=0' )
]

{ #category : 'tests' }
MailMessageTest >> testReadNestedParts [

	| message alternative |
	message := self read: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
		'--XX' 'Content-Type: multipart/alternative; boundary="XX-YY"' ''
		'--XX-YY' 'Content-Type: text/plain' '' 'Hello'
		'--XX-YY' 'Content-Type: text/html' '' '<p>Hello</p>'
		'--XX-YY--' ''
		'--XX' '' 'Bye'
		'--XX--' ).

	self assert: message parts size equals: 2.
	alternative := message parts first.
	self
		assert: alternative body contentType equals: 'multipart/alternative';
		assert: (alternative parts collect: [ :part | part body contentType ]) asArray equals: #( 'text/plain' 'text/html' );
		assert: (message atomicParts collect: [ :part | part bodyText trimRight ]) asArray equals: #( 'Hello' '<p>Hello</p>' 'Bye' )
]

{ #category : 'tests' }
MailMessageTest >> testReadParts [

	{ String cr. String lf. String crlf } do: [ :lineEnd |
		| message |
		message := MailMessage fromRfc822: (lineEnd join: #( 'Content-Type: multipart/mixed; boundary="XX"' ''
			'This is not a part'
			'--XX' 'Content-Type: text/plain' '' 'Hello' 'again'
			'--XX' 'Content-Type: text/html' '' '<p>Hello</p>'
			'--XX--'
			'Nor is this' '' )).
		self
			assert: (message parts collect: [ :part | part body contentType ]) asArray
			equals: #( 'text/plain' 'text/html' );
			assert: (message parts collect: [ :part | part bodyText trimRight ]) asArray
			equals: { (lineEnd join: #( 'Hello' 'again' )). '<p>Hello</p>' } ]
]

{ #category : 'tests' }
MailMessageTest >> testReadQuotedPrintableLineEnds [

	{ String cr. String lf. String crlf } do: [ :lineEnd |
		| message |
		message := MailMessage fromRfc822: (lineEnd join: #( 'Content-Type: text/plain' 'Content-Transfer-Encoding: quoted-printable' ''
			'first=20line' 'second' '' 'thi=' 'rd' )).
		self assert: message bodyText equals: (String cr join: #( 'first line' 'second' '' 'third' '' )) ]
]

{ #category : 'tests' }
MailMessageTest >> testRecipientList [

	| message |
	message := MailMessage fromRfc822:
		           'To: pharo-project@lists.pharo.org, "Pharo Users" <pharo-users@lists.pharo.org>'.
	self
		assert: message recipientList size equals: 2;
		assert: message recipientList first
		equals: 'pharo-project@lists.pharo.org';
		assert: message recipientList second
		equals: 'pharo-users@lists.pharo.org'.

	message
		setField: 'cc'
		toString: '"Pharo Development" <pharo-dev@lists.pharo.org>'.
	self assert: message recipientList size equals: 3.
	self
		assert: message recipientList third
		equals: 'pharo-dev@lists.pharo.org'.

	message
		setField: 'bcc'
		toString: '"Pharo IOT" <pharo-iot@lists.pharo.org>'.
	self assert: message recipientList size equals: 4.
	self
		assert: message recipientList fourth
		equals: 'pharo-iot@lists.pharo.org'
]

{ #category : 'tests' }
MailMessageTest >> testSimpleCreate [

	| message |
	message := MailMessage
		from: 'community@world.st'
		to: { 'pharo-project@lists.gforge.inria.fr'. 'pharo-users@lists.gforge.inria.fr' }
		about: 'Great Progress'
		asFollows: 'Pharo is getting so cool!'.

	self assert: (message text matchesRegex: 'Date\: [[:alpha:]]+, \d+ [[:alpha:]]+ \d+ \d\d\:\d\d\:\d\d [-+]\d\d\d\d
From\: community@world.st
To\: pharo-project@lists.gforge.inria.fr, pharo-users@lists.gforge.inria.fr
Subject\: Great Progress

Pharo is getting so cool!
')
]
