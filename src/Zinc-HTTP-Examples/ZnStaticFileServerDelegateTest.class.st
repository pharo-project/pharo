"
Unit tests for ZnStaticFileServerDelegate
"
Class {
	#name : 'ZnStaticFileServerDelegateTest',
	#superclass : 'TestCase',
	#category : 'Zinc-HTTP-Examples',
	#package : 'Zinc-HTTP-Examples'
}

{ #category : 'private' }
ZnStaticFileServerDelegateTest >> indexHtml [
	^ '<html>
<head><title>Index</title></head>
<body><h1>Hi, i''m the index page</h1></body>
</html>
'
]

{ #category : 'private' }
ZnStaticFileServerDelegateTest >> largeHtml [
	^ String streamContents: [ :out |
		out << '<html><body>'.
		out << 'Les élèves Français'.
		(1 to: 4000) do: [ :each | out print: each ] separatedBy: [ out space ].
		out << '</html></body>' ]
]

{ #category : 'running' }
ZnStaticFileServerDelegateTest >> setUp [
	super setUp.
	ZnFileSystemUtils
		writeStreamFor: 'small.html'
		do: [ :stream |
			stream nextPutAll: self smallHtml ].
	ZnFileSystemUtils
		writeStreamFor: 'large.html'
		do: [ :stream |
			stream nextPutAll: self largeHtml ].
	ZnFileSystemUtils
		writeStreamFor: 'wide.html'
		do: [ :stream |
			stream nextPutAll: self wideHtml ].
	ZnFileSystemUtils
		writeStreamFor: 'index.html'
		do: [ :stream |
			stream nextPutAll: self indexHtml ].
	'web/index.html' asFileReference ensureCreateFile 
		writeStreamDo: [ :stream | stream nextPutAll: self indexHtml ].
]

{ #category : 'private' }
ZnStaticFileServerDelegateTest >> smallHtml [
	^ '<html>
<head><title>Small</title></head>
<body><h1>Small</h1><p>This is a small HTML document</p></body>
</html>
'
]

{ #category : 'running' }
ZnStaticFileServerDelegateTest >> tearDown [
	ZnFileSystemUtils
		deleteIfExists: 'small.html';
		deleteIfExists: 'large.html';
		deleteIfExists: 'wide.html';
		deleteIfExists: 'index.html'.
	'web/index.html' asFileReference ensureDeleteAll parent ensureDelete.
	super tearDown
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testBasicGet [
	self withServerDo: [ :server | | client |
		(client := ZnClient new)
			beOneShot;
			url: server localUrl;
			addPath: #('local-files' 'small.html');
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: client contents equals: self smallHtml.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Modification-Date'))
			equals: (ZnFileSystemUtils modificationTimeFor: 'small.html') asUTC.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Expires')) > (DateAndTime now + 10 days).
		self
			assert: (client response headers at: 'Cache-Control')
			equals: (server delegate maxAgeFor: ZnMimeType textHtml) ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testBasicGetLarge [
	self withServerDo: [ :server | | client |
		(client := ZnClient new)
			beOneShot;
			url: server localUrl;
			addPath: #('local-files' 'large.html');
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: client contents equals: self largeHtml.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Modification-Date'))
			equals: (ZnFileSystemUtils modificationTimeFor: 'large.html') asUTC.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Expires')) > (DateAndTime now + 10 days).
		self
			assert: (client response headers at: 'Cache-Control')
			equals: (server delegate maxAgeFor: ZnMimeType textHtml) ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testBasicGetWide [
	self withServerDo: [ :server | | client |
		(client := ZnClient new)
			beOneShot;
			url: server localUrl;
			addPath: #('local-files' 'wide.html');
			get.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self assert: client contents equals: self wideHtml.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Modification-Date'))
			equals: (ZnFileSystemUtils modificationTimeFor: 'wide.html') asUTC.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Expires')) > (DateAndTime now + 10 days).
		self
			assert: (client response headers at: 'Cache-Control')
			equals: (server delegate maxAgeFor: ZnMimeType textHtml) ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testBasicHead [
	self withServerDo: [ :server | | client |
		(client := ZnClient new)
			beOneShot;
			url: server localUrl;
			addPath: #('local-files' 'small.html');
			head.
		self assert: client isSuccess.
		self assert: client response contentType equals: ZnMimeType textHtml.
		self deny: client response hasEntity.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Modification-Date'))
			equals: (ZnFileSystemUtils modificationTimeFor: 'small.html') asUTC.
		self
			assert: (ZnUtils parseHttpDate: (client response headers at: 'Expires')) > (DateAndTime now + 10 days).
		self
			assert: (client response headers at: 'Cache-Control')
			equals: (server delegate maxAgeFor: ZnMimeType textHtml) ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testIfModifiedSinceNotModified [
	self withServerDo: [ :server | | client |
		(client := ZnClient new)
			beOneShot;
			url: server localUrl;
			addPath: #('local-files' 'small.html');
			"We have to cheat a little bit since our #setUp just created the file,
			it does not alter the semantics of what we try to test"
			setIfModifiedSince: (Date today addDays: 2);
			get.
		self assert: client response isNotModified.
		self deny: client response hasEntity ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testIndexVariations [
	ZnServer withOSAssignedPortDo: [ :server | | staticFileServerDelegate |
		(staticFileServerDelegate := ZnStaticFileServerDelegate new)
			directory: 'web'.
		server delegate: staticFileServerDelegate.
		{ 
			server localUrl.
			'http://localhost:{1}' format: { server port }.
			'http://localhost:{1}/' format: { server port }.
			'http://localhost:{1}/index.html' format: { server port }.
			'http://localhost:{1}?foo' format: { server port }.
			'http://localhost:{1}/?foo' format: { server port }.
			'http://localhost:{1}/index.html?foo' format: { server port } } do: [ :url | 
				| indexHtml |
				indexHtml := ZnClient new beOneShot get: url.
				self assert: indexHtml equals: self indexHtml ] ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testPathTraversalAndSymlinkEscapeRejected [
	| sandbox webRoot secretFile |
	sandbox := FileReference newTempFilePrefix: 'zn-static-traversal-' suffix: 'dir'.
	webRoot := sandbox / 'web'.
	secretFile := sandbox / 'secret-outside-webroot.txt'.
	[
		webRoot ensureCreateDirectory.
		(webRoot / 'index.html') writeStreamDo: [ :out | out nextPutAll: self indexHtml ].
		secretFile writeStreamDo: [ :out | out nextPutAll: 'TOP_SECRET_OUTSIDE_WEBROOT' ].
		ZnServer withOSAssignedPortDo: [ :server |
			| delegate encodedAbsPath payloads |
			(delegate := ZnStaticFileServerDelegate new)
				directory: webRoot.
			server delegate: delegate.

			self assert: (delegate actualFilenameFor: (ZnUrl new
				addPathSegment: '..';
				addPathSegment: secretFile basename;
				yourself)) isNil.

			encodedAbsPath := secretFile asAbsolute pathString copyReplaceAll: '/' with: '%2f'.
			payloads := {
				'/%2e%2e/' , secretFile basename.
				'/%2E%2e/' , secretFile basename.
				'/' , encodedAbsPath.
				'/sub%2f..%2f..%2f' , secretFile basename.
				'/..%5c' , secretFile basename.
				'/index.html%00'
			}.
			payloads do: [ :rawPath |
				| stream response |
				stream := ZdcSocketStream openConnectionToHostNamed: '127.0.0.1' port: server port.
				response := [
					stream
						nextPutAll: ('GET {1} HTTP/1.1' format: { rawPath }) utf8Encoded;
						nextPutAll: #[ 13 10 ];
						nextPutAll: 'Host: localhost' utf8Encoded;
						nextPutAll: #[ 13 10 ];
						nextPutAll: 'Connection: close' utf8Encoded;
						nextPutAll: #[ 13 10 13 10 ];
						flush.
					ZnResponse readFrom: stream ]
					ensure: [ stream close ].
				self assert: response code equals: 404.
				self deny: (response hasEntity and: [ response contents includesSubstring: 'TOP_SECRET_OUTSIDE_WEBROOT' ]) ] ] ]
		ensure: [ sandbox ensureDeleteAll ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testRedirect [
	self
		withServerDo: [ :server |
			| client |
			(client := ZnClient new)
				beOneShot;
				url: server localUrl;
				addPath: #('local-files');
				get.
			self assert: client isSuccess.
			self assert: client response contentType equals: ZnMimeType textHtml.
			self assert: client contents equals: self indexHtml.
			self assert: (ZnUtils parseHttpDate: (client response headers at: 'Modification-Date')) equals: (ZnFileSystemUtils modificationTimeFor: 'index.html') asUTC.
			self assert: (ZnUtils parseHttpDate: (client response headers at: 'Expires')) > (DateAndTime now + 10 days).
			self assert: (client response headers at: 'Cache-Control') equals: (server delegate maxAgeFor: ZnMimeType textHtml) ]
]

{ #category : 'tests' }
ZnStaticFileServerDelegateTest >> testSymlinkContainmentAndLegitimateSymlinks [
	| sandbox outsideDir webRoot secretFile symlinkFile hop1File hop2File dirLink trickyLink legitTarget relLegitLink webLinkDir delegate symlinkedRootDelegate failingCandidate |
	OSPlatform current isWindows ifTrue: [ ^ self ].
	sandbox := FileReference newTempFilePrefix: 'zn-static-symlinks-' suffix: 'dir'.
	outsideDir := sandbox / 'outside' / 'sub'.
	webRoot := sandbox / 'web'.
	secretFile := sandbox / 'outside' / 'secret-outside-webroot.txt'.
	symlinkFile := webRoot / 'leak.html'.
	hop2File := webRoot / 'sub' / 'hop2.html'.
	hop1File := webRoot / 'hop1.html'.
	dirLink := webRoot / 'dirlink'.
	trickyLink := webRoot / 'tricky.html'.
	legitTarget := webRoot / 'sub' / 'legit.html'.
	relLegitLink := webRoot / 'rel-legit.html'.
	webLinkDir := sandbox / 'web-root-symlink'.
	[
		outsideDir ensureCreateDirectory.
		(webRoot / 'sub') ensureCreateDirectory.
		(webRoot / 'index.html') writeStreamDo: [ :out | out nextPutAll: self indexHtml ].
		secretFile writeStreamDo: [ :out | out nextPutAll: 'TOP_SECRET_OUTSIDE_WEBROOT' ].
		legitTarget writeStreamDo: [ :out | out nextPutAll: 'LEGIT_IN_SUB' ].

		self assert: (LibC system: ('ln -sf ''../outside/secret-outside-webroot.txt'' ''{1}''' format: { symlinkFile fullName })) equals: 0.
		self assert: symlinkFile symlinkEntry isSymlink.
		self assert: (LibC system: ('ln -sf ''{1}'' ''{2}''' format: { secretFile asAbsolute fullName. hop2File fullName })) equals: 0.
		self assert: (LibC system: ('ln -sf ''{1}'' ''{2}''' format: { hop2File asAbsolute fullName. hop1File fullName })) equals: 0.
		self assert: (LibC system: ('ln -sf ''../outside/sub'' ''{1}''' format: { dirLink fullName })) equals: 0.
		self assert: (LibC system: ('ln -sf ''dirlink/../secret-outside-webroot.txt'' ''{1}''' format: { trickyLink fullName })) equals: 0.
		self assert: (LibC system: ('ln -sf ''sub/legit.html'' ''{1}''' format: { relLegitLink fullName })) equals: 0.
		self assert: (LibC system: ('ln -sf ''{1}'' ''{2}''' format: { webRoot asAbsolute fullName. webLinkDir fullName })) equals: 0.

		delegate := ZnStaticFileServerDelegate new directory: webRoot; yourself.
		self assert: (delegate actualFilenameFor: 'http://localhost/leak.html' asZnUrl) isNil.
		self assert: (delegate actualFilenameFor: 'http://localhost/hop1.html' asZnUrl) isNil.
		self assert: (delegate actualFilenameFor: 'http://localhost/tricky.html' asZnUrl) isNil.
		self assert: (delegate actualFilenameFor: 'http://localhost/rel-legit.html' asZnUrl) notNil.

		failingCandidate := (Object newAnonymousSubclass
			compile: 'symlinkEntry FileException signal: ''stat error''';
			yourself) new.
		self assert: (delegate symlinkTargetPathFor: failingCandidate) isNil.

		symlinkedRootDelegate := ZnStaticFileServerDelegate new directory: webLinkDir; yourself.
		self assert: (symlinkedRootDelegate actualFilenameFor: 'http://localhost/index.html' asZnUrl) notNil ]
		ensure: [ sandbox ensureDeleteAll ]
]

{ #category : 'private' }
ZnStaticFileServerDelegateTest >> wideHtml [
	^ '<html><h1>Czech is in Czech {1}e{2}tina.</h1></html>' format: { 269 asCharacter. 353 asCharacter}
]

{ #category : 'private' }
ZnStaticFileServerDelegateTest >> withServerDo: block [
	ZnServer withOSAssignedPortDo: [ :server | | staticFileServerDelegate |
		(staticFileServerDelegate := ZnStaticFileServerDelegate new)
			prefixFromString: 'local-files';
			directory: ZnFileSystemUtils defaultDirectory;
			mimeTypeExpirations: ZnStaticFileServerDelegate defaultMimeTypeExpirations.
		server delegate: staticFileServerDelegate.
		block cull: server ]
]
