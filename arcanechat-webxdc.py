# arcanechat-webxdc.py -- runs one webxdc app or call of arcanechat.el in a window.
#
# Started by Emacs as: python arcanechat-webxdc.py FILE CONFIG-JSON
# FILE is the app, a .xdc, or with mode call in CONFIG the calls web app,
# one .html file, which gets WebRTC, the camera and the microphone; with
# mode record, FILE is where a voice message is recorded to, as AAC in .m4a,
# which every Delta Chat client plays; with mode thumbs, it reads lines with a
# src and a dst from stdin and writes a square thumbnail of each image src
# to dst; with mode photo, FILE is where a photo from the camera goes, as
# JPEG, once taken and accepted; with mode html, FILE is the HTML part of a message, shown as a
# static page: no scripts, nothing from the internet, a link clicked goes
# to Emacs to open in the browser.
# It shows the app in a sandboxed Qt WebEngine view: the files come from
# the zip under the webxdc: scheme, every other request is blocked, and
# WebRTC has no way out.  The webxdc API is a script in the page that
# talks to this program over a web channel, and this program to Emacs over
# stdin and stdout, one JSON object per line; Emacs talks to core.
#
import base64, json, mimetypes, os, sys, threading, zipfile

NL = chr(10)
# WebRTC may only go through the proxy, which is not there
CHROMIUM = ['--webrtc-ip-handling-policy=disable_non_proxied_udp', '--force-webrtc-ip-handling-policy',
            '--proxy-server=socks5://127.0.0.1:9', '--proxy-bypass-list=<-loopback>']

from PySide6.QtCore import QByteArray, QBuffer, QFile, QIODevice, QObject, Qt, QUrl, Signal, Slot
from PySide6.QtNetwork import QNetworkProxy
from PySide6.QtWebChannel import QWebChannel
from PySide6.QtWebEngineCore import (QWebEnginePage, QWebEnginePermission, QWebEngineProfile,
                                     QWebEngineScript,
                                     QWebEngineSettings, QWebEngineUrlRequestInterceptor,
                                     QWebEngineUrlRequestJob, QWebEngineUrlScheme,
                                     QWebEngineUrlSchemeHandler)
from PySide6.QtWebEngineWidgets import QWebEngineView
from PySide6.QtWidgets import QApplication, QFileDialog, QMainWindow

ALLOWED = ('webxdc', 'data', 'blob')
# a second wall after the interceptor; Q is the single quote CSP needs
Q = bytes([39])
CSP = b'default-src webxdc: data: blob: ' + Q + b'unsafe-inline' + Q + b' ' + Q + b'unsafe-eval' + Q
# a message shows with its styles and its images, and runs nothing
HTML_CSP = (b'default-src webxdc: data: ' + Q + b'unsafe-inline' + Q + b'; script-src ' + Q + b'none' + Q
            + b'; object-src ' + Q + b'none' + Q + b'; frame-src ' + Q + b'none' + Q)


class Page(QWebEnginePage):
    # links clicked in a message go to Emacs, which opens them in the browser
    links = False

    # what the app logs goes to Emacs, for its log and for tests
    def javaScriptConsoleMessage(self, level, text, line, source):
        emit({'op': 'console', 'text': text})

    def acceptNavigationRequest(self, url, kind, main_frame):
        if self.links and url.scheme() != 'webxdc':
            if (kind == QWebEnginePage.NavigationType.NavigationTypeLinkClicked
                    and url.scheme() in ('http', 'https', 'mailto')):
                emit({'op': 'link', 'url': url.toString()})
            return False
        return super().acceptNavigationRequest(url, kind, main_frame)

# WebRTC could reach the internet past everything else, so it goes, in every frame
NO_WEBRTC = '''
(function () {
  var names = ['RTCPeerConnection', 'webkitRTCPeerConnection', 'RTCDataChannel', 'RTCIceCandidate',
               'RTCSessionDescription', 'RTCRtpSender', 'RTCRtpReceiver', 'RTCRtpTransceiver',
               'RTCIceTransport', 'RTCDtlsTransport', 'RTCSctpTransport', 'RTCCertificate',
               'RTCEncodedAudioFrame', 'RTCEncodedVideoFrame', 'RTCRtpScriptTransform'];
  function scrub(w) {
    try {
      if (!w || w.__noWebrtc) return;
      names.forEach(function (name) {
        try { Object.defineProperty(w, name, {value: undefined, writable: false, configurable: false}); }
        catch (e) {}
      });
      Object.defineProperty(w, '__noWebrtc', {value: true});
      w.open = function () { return null; };
      for (var i = 0; i < w.length; i++) scrub(w[i]);
    } catch (e) {}
  }
  scrub(window);
  // frames without a document of their own, like about:blank, get no user
  // scripts; every way the page can add one scrubs the frames right after
  function scrubAll() { for (var i = 0; i < window.length; i++) scrub(window[i]); }
  function wrap(proto, name) {
    var d = Object.getOwnPropertyDescriptor(proto, name);
    if (!d) return;
    if (typeof d.value === 'function') {
      var f = d.value;
      d.value = function () { var r = f.apply(this, arguments); scrubAll(); return r; };
    } else if (d.set) {
      var set = d.set;
      d.set = function (v) { set.call(this, v); scrubAll(); };
    }
    Object.defineProperty(proto, name, d);
  }
  [[Node.prototype, ['appendChild', 'insertBefore', 'replaceChild']],
   [Element.prototype, ['append', 'prepend', 'after', 'before', 'replaceWith', 'replaceChildren',
                        'insertAdjacentElement', 'insertAdjacentHTML', 'innerHTML', 'outerHTML',
                        'setHTMLUnsafe']],
   [ShadowRoot.prototype, ['innerHTML', 'setHTMLUnsafe']],
   [Document.prototype, ['write', 'writeln', 'append', 'prepend', 'replaceChildren']],
   [Range.prototype, ['insertNode', 'surroundContents']]].forEach(function (pair) {
     pair[1].forEach(function (name) { wrap(pair[0], name); });
  });
  ['contentWindow', 'contentDocument'].forEach(function (name) {
    var d = Object.getOwnPropertyDescriptor(HTMLIFrameElement.prototype, name);
    var get = d.get;
    d.get = function () { var r = get.call(this); scrubAll(); return r; };
    Object.defineProperty(HTMLIFrameElement.prototype, name, d);
  });
  new MutationObserver(scrubAll).observe(document, {childList: true, subtree: true});
})();
'''

SHIM = '''
(function () {
  var config = CONFIG_JSON, bridge = null, queue = [], pending = {}, next = 1;
  var listener = null, serial = 0, fetching = null, again = false, realtime = null;
  function post(m) { if (bridge) bridge.send(JSON.stringify(m)); else queue.push(m); }
  function call(op, args) {
    return new Promise(function (resolve, reject) {
      var id = next++; pending[id] = [resolve, reject]; args.op = op; args.id = id; post(args);
    });
  }
  function fetchUpdates() {
    if (!listener) return Promise.resolve();
    if (fetching) { again = true; return fetching; }
    fetching = call('getUpdates', {serial: serial}).then(function (updates) {
      updates.forEach(function (u) { serial = u.serial; listener(u); });
      fetching = null;
      if (again) { again = false; return fetchUpdates(); }
    });
    return fetching;
  }
  function toBase64(bytes) {
    var s = ''; for (var i = 0; i < bytes.length; i++) s += String.fromCharCode(bytes[i]);
    return btoa(s);
  }
  function fromBase64(b64) {
    var s = atob(b64), bytes = new Uint8Array(s.length);
    for (var i = 0; i < s.length; i++) bytes[i] = s.charCodeAt(i);
    return bytes;
  }
  new QWebChannel(qt.webChannelTransport, function (channel) {
    bridge = channel.objects.bridge;
    bridge.deliver.connect(function (text) {
      var m = JSON.parse(text);
      if (m.op === 'result' && pending[m.id]) {
        var p = pending[m.id]; delete pending[m.id];
        if (m.error) p[1](new Error(m.error)); else p[0](m.result);
      } else if (m.op === 'updates') { fetchUpdates(); }
      else if (m.op === 'realtime' && realtime) { realtime(new Uint8Array(m.data)); }
    });
    queue.forEach(function (m) { bridge.send(JSON.stringify(m)); }); queue = [];
  });
  window.webxdc = {
    selfAddr: config.selfAddr,
    selfName: config.selfName,
    sendUpdateInterval: 1000,
    sendUpdateMaxSize: 128000,
    setUpdateListener: function (cb, startSerial) {
      listener = cb; serial = startSerial || 0; return fetchUpdates();
    },
    sendUpdate: function (update, descr) {
      post({op: 'sendUpdate', update: update, descr: descr || ''});
    },
    sendToChat: function (content) {
      var file = content.file;
      function send(b64) {
        return call('sendToChat', {text: content.text || null,
                                   file: file ? {name: file.name, base64: b64} : null});
      }
      if (!file) return send(null);
      if (file.base64 !== undefined) return send(file.base64);
      if (file.plainText !== undefined) return send(toBase64(new TextEncoder().encode(file.plainText)));
      return file.blob.arrayBuffer().then(function (b) { return send(toBase64(new Uint8Array(b))); });
    },
    importFiles: function (filter) {
      return call('importFiles', {filter: filter || {}}).then(function (files) {
        return files.map(function (f) { return new File([fromBase64(f.base64)], f.name); });
      });
    },
    joinRealtimeChannel: function () {
      post({op: 'joinRealtime'});
      return {
        setListener: function (cb) { realtime = cb; },
        send: function (data) { post({op: 'sendRealtime', data: Array.from(data)}); },
        leave: function () { realtime = null; post({op: 'leaveRealtime'}); }
      };
    }
  };
})();
'''


CALLS_SHIM = '''
(function () {
  var config = CONFIG_JSON, bridge = null, queue = [], pending = {}, next = 1;
  function post(m) { if (bridge) bridge.send(JSON.stringify(m)); else queue.push(m); }
  function call(op, args) {
    return new Promise(function (resolve, reject) {
      var id = next++; pending[id] = [resolve, reject]; args.op = op; args.id = id; post(args);
    });
  }
  new QWebChannel(qt.webChannelTransport, function (channel) {
    bridge = channel.objects.bridge;
    bridge.deliver.connect(function (text) {
      var m = JSON.parse(text);
      if (m.op === 'result' && pending[m.id]) {
        var p = pending[m.id]; delete pending[m.id];
        if (m.error) p[1](new Error(m.error)); else p[0](m.result);
      } else if (m.op === 'hash') { location.hash = m.hash; }
    });
    queue.forEach(function (m) { bridge.send(JSON.stringify(m)); }); queue = [];
  });
  // an incoming call rings in its window, with the ringtone chosen or a
  // tone, until it is answered or declined, or the window goes
  var stop = null;
  function tone() {
    var ctx = new AudioContext(), stopped = false, timer = null;
    function burst() {
      if (stopped) return;
      var gain = ctx.createGain();
      gain.gain.value = 0.15;
      gain.connect(ctx.destination);
      [440, 480].forEach(function (f) {
        var o = ctx.createOscillator();
        o.frequency.value = f; o.connect(gain); o.start(); o.stop(ctx.currentTime + 2);
      });
      timer = setTimeout(burst, 6000);
    }
    burst();
    return function () { stopped = true; clearTimeout(timer); ctx.close(); };
  }
  function startRinging() {
    if (!config.ringtone) { stop = tone(); console.log('ringing: tone'); return; }
    var audio = new Audio(config.ringtone), fallback = null;
    audio.loop = true;
    stop = function () { audio.pause(); if (fallback) fallback(); };
    audio.play().then(function () { console.log('ringing: ringtone'); }, function (e) {
      console.log('ringtone failed: ' + e + ', ringing: tone');
      if (stop) fallback = tone();
    });
  }
  function stopRinging() {
    if (stop) { var s = stop; stop = null; s(); console.log('ringing stopped'); }
  }
  if (config.ringing) {
    startRinging();
    // a click or a key on the answer screen, or an answer from Emacs, ends it
    window.addEventListener('pointerdown', stopRinging, true);
    window.addEventListener('keydown', stopRinging, true);
    window.addEventListener('hashchange', function () {
      if (location.hash.indexOf('#acceptCall') === 0) stopRinging();
    });
    window.addEventListener('pagehide', stopRinging);
  }
  // what goes wrong in the calls app reaches the log
  window.addEventListener('unhandledrejection', function (e) { console.log('unhandled: ' + e.reason); });
  window.addEventListener('error', function (e) { console.log('error: ' + e.message); });
  window.calls = {
    startCall: function (offer) { post({op: 'startCall', payload: offer}); },
    acceptCall: function (answer) { stopRinging(); post({op: 'acceptCall', payload: answer}); },
    endCall: function () { stopRinging(); post({op: 'endCall'}); },
    getIceServers: function () { return call('getIceServers', {}); },
    getAvatar: function () { return config.avatar; }
  };
})();
'''


# Pythons and systems that do not know them yet; WebAssembly compiles while
# loading only with its own type
mimetypes.add_type('application/wasm', '.wasm')
mimetypes.add_type('text/javascript', '.mjs')


def window_icon(files, config, calling):
    from PySide6.QtGui import QIcon, QPixmap
    data = None
    if calling:
        if config.get('avatar'):
            with open(config['avatar'], 'rb') as f:
                data = f.read()
    else:
        for name in ('icon.png', 'icon.jpg'):
            try:
                data = files.read(name)
                break
            except KeyError:
                pass
    pixmap = QPixmap()
    if data and pixmap.loadFromData(data):
        return QIcon(pixmap)
    return None


def emit(message):
    sys.stdout.write(json.dumps(message) + NL)
    sys.stdout.flush()


class Files(QWebEngineUrlSchemeHandler):
    # the files of the app, from its zip
    def __init__(self, path, parent, single=False, internet=False, csp=CSP):
        super().__init__(parent)
        self.internet = internet
        self.csp = csp
        if single:
            with open(path, 'rb') as f:
                self.zip = {'index.html': f.read()}
        else:
            self.zip = zipfile.ZipFile(path)

    def read(self, name):
        if isinstance(self.zip, dict):
            return self.zip[name]
        return self.zip.read(name)

    def requestStarted(self, job):
        name = job.requestUrl().path().lstrip('/') or 'index.html'
        if name == 'webxdc.js' and not isinstance(self.zip, dict):
            # the API is in the page already, before the app runs
            data, mime = b'', 'text/javascript'
        else:
            try:
                data = self.read(name)
            except KeyError:
                job.fail(QWebEngineUrlRequestJob.Error.UrlNotFound)
                return
            mime = mimetypes.guess_type(name)[0] or 'application/octet-stream'
        # inherited by frames without a document of their own, like about:blank
        if not self.internet:
            job.setAdditionalResponseHeaders({QByteArray(b'Content-Security-Policy'): [QByteArray(self.csp)]})
        buffer = QBuffer(job)
        buffer.setData(QByteArray(data))
        buffer.open(QIODevice.OpenModeFlag.ReadOnly)
        job.reply(QByteArray(mime.encode()), buffer)


class Sandbox(QWebEngineUrlRequestInterceptor):
    # nothing leaves the app: no internet, no local files; an app core
    # grants the internet, like the maps, gets the web but no local files
    def __init__(self, parent, internet=False):
        super().__init__(parent)
        self.allowed = ALLOWED + (('http', 'https', 'ws', 'wss') if internet else ())

    def interceptRequest(self, info):
        if info.requestUrl().scheme() not in self.allowed:
            info.block(True)


class Bridge(QObject):
    deliver = Signal(str)
    from_emacs = Signal(str)

    def __init__(self, window):
        super().__init__()
        self.window = window
        self.from_emacs.connect(self.handle)

    @Slot(str)
    def send(self, text):
        message = json.loads(text)
        if message.get('op') == 'importFiles':
            self.deliver.emit(json.dumps({'op': 'result', 'id': message['id'],
                                          'result': self.import_files(message.get('filter', {}))}))
        else:
            emit(message)

    def import_files(self, filter):
        patterns = ' '.join('*' + e if e.startswith('.') else e
                            for e in (filter.get('extensions') or filter.get('mimeTypes') or []))
        if filter.get('multiple'):
            names = QFileDialog.getOpenFileNames(self.window, 'Import', '', patterns)[0]
        else:
            name = QFileDialog.getOpenFileName(self.window, 'Import', '', patterns)[0]
            names = [name] if name else []
        files = []
        for name in names:
            with open(name, 'rb') as f:
                files.append({'name': os.path.basename(name),
                              'base64': base64.b64encode(f.read()).decode()})
        return files

    @Slot(str)
    def handle(self, line):
        message = json.loads(line)
        if message.get('op') == 'raise':
            self.window.show()
            self.window.raise_()
            self.window.activateWindow()
        elif message.get('op') == 'close':
            self.window.close()
        elif message.get('op') == 'hash':
            # only base64, url-encoded, and the command: no quote to break out of
            hash = ''.join(c for c in message['hash'] if c.isalnum() or c in '#=%')
            self.window.page.runJavaScript('location.hash = ' + chr(39) + hash + chr(39))
        else:
            self.deliver.emit(line)


class Window(QMainWindow):
    # Emacs hears of the window closing, to end a call still going
    def closeEvent(self, event):
        emit({'op': 'closed'})
        super().closeEvent(event)


def grant_media(permission):
    # a call needs the camera and the microphone, nothing else
    kinds = QWebEnginePermission.PermissionType
    if permission.permissionType() in (kinds.MediaAudioCapture, kinds.MediaVideoCapture,
                                       kinds.MediaAudioVideoCapture):
        permission.grant()
    else:
        permission.deny()


def read_emacs(bridge):
    for line in sys.stdin:
        if line.strip():
            bridge.from_emacs.emit(line.strip())
    # Emacs went away
    bridge.from_emacs.emit(json.dumps({'op': 'close'}))


def main_record(path, config):
    # a small window, recording from the microphone until Send or Cancel
    from PySide6.QtCore import QTimer
    from PySide6.QtMultimedia import (QAudioBuffer, QAudioBufferInput, QAudioFormat, QAudioInput,
                                      QMediaCaptureSession, QMediaDevices, QMediaFormat, QMediaRecorder)
    from PySide6.QtWidgets import QHBoxLayout, QLabel, QPushButton, QVBoxLayout, QWidget
    app = QApplication(sys.argv[:1])
    # tests have no microphone: a tone of so many seconds stands in for it
    tone = config.get('test_tone')
    if not tone and not QMediaDevices.audioInputs():
        emit({'op': 'error', 'text': 'No microphone found'})
        return 1
    session = QMediaCaptureSession()
    if tone:
        feed = QAudioBufferInput()
        session.setAudioBufferInput(feed)
    else:
        microphone = QAudioInput(QMediaDevices.defaultAudioInput())
        session.setAudioInput(microphone)
    recorder = QMediaRecorder()
    session.setRecorder(recorder)
    media = QMediaFormat(QMediaFormat.FileFormat.Mpeg4Audio)
    media.setAudioCodec(QMediaFormat.AudioCodec.AAC)
    recorder.setMediaFormat(media)
    recorder.setQuality(QMediaRecorder.Quality.NormalQuality)
    recorder.setOutputLocation(QUrl.fromLocalFile(path))
    state = {'send': False, 'done': False}

    def finish(send):
        if not state['done']:
            state['send'] = send
            recorder.stop()

    def stopped(rstate):
        if rstate != QMediaRecorder.RecorderState.StoppedState or state['done']:
            return
        state['done'] = True
        written = recorder.actualLocation().toLocalFile() or path
        if state['send'] and os.path.exists(written) and os.path.getsize(written) > 0:
            emit({'op': 'recorded', 'file': written, 'duration': recorder.duration()})
        else:
            if os.path.exists(written):
                os.remove(written)
            emit({'op': 'cancelled'})
        app.quit()

    def failed(error, text):
        emit({'op': 'error', 'text': text})
        state['done'] = True
        app.quit()

    recorder.recorderStateChanged.connect(stopped)
    recorder.errorOccurred.connect(failed)

    class Recording(QWidget):
        def closeEvent(self, event):
            finish(False)
            super().closeEvent(event)

    window = Recording()
    window.setWindowTitle(config['title'])
    label = QLabel('Recording 0:00')
    send = QPushButton('Send')
    cancel = QPushButton('Cancel')
    pause = QPushButton('Pause')
    send.clicked.connect(lambda: finish(True))
    cancel.clicked.connect(lambda: finish(False))

    def toggle():
        # a pause leaves out what comes meanwhile; Resume goes on in the same file
        if recorder.recorderState() == QMediaRecorder.RecorderState.RecordingState:
            recorder.pause()
            pause.setText('Resume')
            emit({'op': 'paused'})
        elif recorder.recorderState() == QMediaRecorder.RecorderState.PausedState:
            recorder.record()
            pause.setText('Pause')
            emit({'op': 'resumed'})

    pause.clicked.connect(toggle)
    buttons = QHBoxLayout()
    buttons.addWidget(cancel)
    buttons.addWidget(pause)
    buttons.addWidget(send)
    layout = QVBoxLayout(window)
    layout.addWidget(label)
    layout.addLayout(buttons)
    send.setDefault(True)
    clock = QTimer(window)
    clock.timeout.connect(lambda: label.setText(
        ('Paused' if recorder.recorderState() == QMediaRecorder.RecorderState.PausedState else 'Recording')
        + ' %d:%02d' % divmod(recorder.duration() // 1000, 60)))
    clock.start(250)

    if tone:
        rate = 16000
        audio = QAudioFormat()
        audio.setSampleRate(rate)
        audio.setChannelCount(1)
        audio.setSampleFormat(QAudioFormat.SampleFormat.Int16)
        sent = {'samples': 0, 'recorded': 0}
        total = int(tone * rate)

        # a tenth of a second every tenth of a second, as a microphone gives it
        def more():
            import math
            if sent['samples'] >= total:
                tick.stop()
                QTimer.singleShot(200, lambda: finish(True))
                return
            n = min(rate // 10, total - sent['samples'])
            start = sent['samples']
            sent['samples'] += n
            # while paused it goes on, as a microphone does, and is left out
            if recorder.recorderState() == QMediaRecorder.RecorderState.RecordingState:
                data = b''.join(int(8000 * math.sin(2 * math.pi * 440 * (start + i) / rate)).to_bytes(
                    2, 'little', signed=True) for i in range(n))
                feed.sendAudioBuffer(QAudioBuffer(QByteArray(data), audio, sent['recorded'] * 1000000 // rate))
                sent['recorded'] += n

        tick = QTimer(window)
        tick.timeout.connect(more)
        tick.start(100)
        # tests pause the tone for a while, and resume it
        if config.get('test_pause'):
            at, length = config['test_pause']
            QTimer.singleShot(int(at * 1000), toggle)
            QTimer.singleShot(int((at + length) * 1000), toggle)

    def start():
        recorder.record()
        window.show()

    # macOS and the like ask the user once for the microphone
    try:
        from PySide6.QtCore import QMicrophonePermission
        permission = QMicrophonePermission()
        if not tone and app.checkPermission(permission) != Qt.PermissionStatus.Granted:
            def answered(result):
                if app.checkPermission(permission) == Qt.PermissionStatus.Granted:
                    start()
                else:
                    emit({'op': 'error', 'text': 'No access to the microphone'})
                    app.quit()
            app.requestPermission(permission, answered)
        else:
            start()
    except ImportError:
        start()
    threading.Thread(target=read_emacs_record, args=(finish,), daemon=True).start()
    return app.exec()


def read_emacs_record(finish):
    for line in sys.stdin:
        pass
    # Emacs went away: nothing is sent
    finish(False)


def main_thumbs(config):
    # the JPEG reader decodes at an eighth of the size if that is enough,
    # which takes a photo of a phone milliseconds instead of a tenth of a second
    from PySide6.QtCore import QCoreApplication, QRect, QSize
    from PySide6.QtGui import QImageReader
    app = QCoreApplication(sys.argv[:1])
    side = int(config.get('side') or 120)
    for line in sys.stdin:
        if not line.strip():
            continue
        job = json.loads(line)
        src, dst = job['src'], job['dst']
        ok = False
        try:
            reader = QImageReader(src)
            reader.setAutoTransform(True)
            size = reader.size()
            if size.isValid() and size.width() > 0 and size.height() > 0:
                scale = max(side / size.width(), side / size.height())
                if scale < 1:
                    reader.setScaledSize(QSize(max(side, round(size.width() * scale)),
                                               max(side, round(size.height() * scale))))
            image = reader.read()
            if not image.isNull():
                # the middle, cut to a square
                small = min(image.width(), image.height())
                image = image.copy(QRect((image.width() - small) // 2, (image.height() - small) // 2,
                                         small, small))
                if small != side:
                    image = image.scaled(side, side, Qt.AspectRatioMode.IgnoreAspectRatio,
                                         Qt.TransformationMode.SmoothTransformation)
                os.makedirs(os.path.dirname(dst), exist_ok=True)
                part = dst + '.part'
                kind = 'PNG' if image.hasAlphaChannel() else 'JPG'
                if image.save(part, kind, 85):
                    os.replace(part, dst)
                    ok = True
        except Exception as e:
            emit({'op': 'console', 'text': 'thumbnail of ' + src + ': ' + str(e)})
        emit({'op': 'thumb', 'src': src, 'dst': dst, 'ok': ok})
    return 0


def main_photo(path, config):
    # the camera in a window: Take Photo, then Attach or Retake
    from PySide6.QtGui import QColor, QImage, QPixmap
    from PySide6.QtMultimedia import QCamera, QImageCapture, QMediaCaptureSession, QMediaDevices
    from PySide6.QtMultimediaWidgets import QVideoWidget
    from PySide6.QtWidgets import QHBoxLayout, QLabel, QPushButton, QStackedWidget, QVBoxLayout, QWidget
    app = QApplication(sys.argv[:1])
    # tests have no camera: a picture of one color stands in for it
    test = config.get('test')
    if not test and not QMediaDevices.videoInputs():
        emit({'op': 'error', 'text': 'No camera found'})
        return 1
    state = {'done': False}

    def finish(file):
        if state['done']:
            return
        state['done'] = True
        if file:
            emit({'op': 'photo', 'file': file})
        else:
            if os.path.exists(path):
                os.remove(path)
            emit({'op': 'cancelled'})
        app.quit()

    class Photo(QWidget):
        def closeEvent(self, event):
            finish(None)
            super().closeEvent(event)

    window = Photo()
    window.setWindowTitle(config['title'])
    window.resize(640, 560)
    pages = QStackedWidget()
    viewfinder = QVideoWidget()
    preview = QLabel()
    preview.setAlignment(Qt.AlignmentFlag.AlignCenter)
    pages.addWidget(viewfinder)
    pages.addWidget(preview)
    cancel = QPushButton('Cancel')
    take = QPushButton('Take Photo')
    retake = QPushButton('Retake')
    attach = QPushButton('Attach')
    buttons = QHBoxLayout()
    for button in (cancel, retake, take, attach):
        buttons.addWidget(button)
    layout = QVBoxLayout(window)
    layout.addWidget(pages)
    layout.addLayout(buttons)

    def show_taken(file):
        pixmap = QPixmap(file)
        preview.setPixmap(pixmap.scaled(pages.size(), Qt.AspectRatioMode.KeepAspectRatio,
                                        Qt.TransformationMode.SmoothTransformation))
        state['file'] = file
        pages.setCurrentIndex(1)
        take.hide()
        retake.show()
        attach.show()
        attach.setDefault(True)

    def show_camera():
        pages.setCurrentIndex(0)
        retake.hide()
        attach.hide()
        take.show()
        take.setDefault(True)

    if test:
        def shoot():
            image = QImage(640, 480, QImage.Format.Format_RGB32)
            image.fill(QColor(30, 120, 200))
            image.save(path, 'JPG', 90)
            show_taken(path)
    else:
        camera = QCamera(QMediaDevices.defaultVideoInput())
        session = QMediaCaptureSession()
        session.setCamera(camera)
        capture = QImageCapture()
        session.setImageCapture(capture)
        session.setVideoOutput(viewfinder)
        capture.imageSaved.connect(lambda _id, file: show_taken(file))
        capture.errorOccurred.connect(lambda _id, _error, text: emit({'op': 'error', 'text': text}))
        camera.errorOccurred.connect(lambda _error, text: emit({'op': 'error', 'text': text}))
        camera.start()

        def shoot():
            if os.path.exists(path):
                os.remove(path)
            capture.captureToFile(path)

    take.clicked.connect(shoot)
    retake.clicked.connect(show_camera)
    attach.clicked.connect(lambda: finish(state.get('file')))
    cancel.clicked.connect(lambda: finish(None))
    show_camera()
    window.show()
    if test:
        # take it and attach it, as a click on each would
        from PySide6.QtCore import QTimer
        QTimer.singleShot(300, shoot)
        QTimer.singleShot(600, lambda: finish(state.get('file')))
    return app.exec()


def main():
    path, config = sys.argv[1], json.loads(sys.argv[2])
    if config.get('mode') == 'record':
        sys.exit(main_record(path, config))
    if config.get('mode') == 'photo':
        sys.exit(main_photo(path, config))
    if config.get('mode') == 'thumbs':
        sys.exit(main_thumbs(config))
    calling = config.get('mode') == 'call'
    html = config.get('mode') == 'html'
    internet = bool(config.get('internet')) and not html
    scheme = QWebEngineUrlScheme(b'webxdc')
    scheme.setSyntax(QWebEngineUrlScheme.Syntax.Host)
    # like a web server: fetch(), as for WebAssembly, and module scripts work
    flags = QWebEngineUrlScheme.Flag
    scheme.setFlags(flags.SecureScheme | flags.CorsEnabled | flags.FetchApiAllowed)
    QWebEngineUrlScheme.registerScheme(scheme)
    # a name of its own, so that the task bar shows each app apart, not
    # all of them as one python3 (WM_CLASS on X11, the app id on Wayland)
    name = config.get('name') or config['title']
    QApplication.setApplicationName(name)
    app_id = 'arcanechat-' + ''.join(c if c.isalnum() else '-' for c in name.lower())
    QApplication.setDesktopFileName(app_id)
    # the Chromium switches go on the command line, where Qt WebEngine reads
    # them; the first word is the program, the first part of WM_CLASS
    app = QApplication([app_id] + ([] if internet else CHROMIUM))
    if not internet:
        # whatever finds a way past the interceptor meets a proxy that is not there
        QNetworkProxy.setApplicationProxy(QNetworkProxy(QNetworkProxy.ProxyType.Socks5Proxy, '127.0.0.1', 9))

    # an app keeps its storage; a call keeps nothing, off the record
    if config.get('storage'):
        profile = QWebEngineProfile(config['profile'], app)
        profile.setPersistentStoragePath(config['storage'])
    else:
        profile = QWebEngineProfile(app)
    profile.setHttpCacheType(QWebEngineProfile.HttpCacheType.NoCache)
    sandbox = Sandbox(profile, internet)
    profile.setUrlRequestInterceptor(sandbox)
    files = Files(path, profile, single=calling or html, internet=internet, csp=HTML_CSP if html else CSP)
    profile.installUrlSchemeHandler(b'webxdc', files)

    qwebchannel = QFile(':/qtwebchannel/qwebchannel.js')
    qwebchannel.open(QIODevice.OpenModeFlag.ReadOnly)
    script = QWebEngineScript()
    script.setName('webxdc')
    if calling:
        # the chat's image and the ringtone are files of the page, not data in
        # the command line, which has a limit
        urls = {}
        for key in ('avatar', 'ringtone'):
            if config.get(key):
                name = key + os.path.splitext(config[key])[1]
                with open(config[key], 'rb') as f:
                    files.zip[name] = f.read()
                urls[key] = 'webxdc://app/' + name
        api = CALLS_SHIM.replace('CONFIG_JSON', json.dumps({'avatar': urls.get('avatar'),
                                                            'ringtone': urls.get('ringtone'),
                                                            'ringing': bool(config.get('ringing'))}))
    else:
        api = SHIM.replace('CONFIG_JSON', json.dumps({'selfAddr': config.get('selfAddr'),
                                                     'selfName': config.get('selfName')}))
    script.setSourceCode(bytes(qwebchannel.readAll()).decode() + api)
    script.setInjectionPoint(QWebEngineScript.InjectionPoint.DocumentCreation)
    script.setWorldId(QWebEngineScript.ScriptWorldId.MainWorld)
    script.setRunsOnSubFrames(False)
    if not html:
        profile.scripts().insert(script)
    guard = QWebEngineScript()
    guard.setName('no-webrtc')
    guard.setSourceCode(NO_WEBRTC)
    guard.setInjectionPoint(QWebEngineScript.InjectionPoint.DocumentCreation)
    guard.setWorldId(QWebEngineScript.ScriptWorldId.MainWorld)
    guard.setRunsOnSubFrames(True)
    if not calling and not html:
        profile.scripts().insert(guard)

    window = Window()
    window.setWindowTitle(config['title'])
    # the icon of the app, or the image of the chat called
    icon = window_icon(files, config, calling)
    if icon:
        app.setWindowIcon(icon)
        window.setWindowIcon(icon)
    emit({'op': 'console', 'text': 'window ' + app_id + (' with its icon' if icon else ' without an icon')})
    window.resize(*((800, 900) if html else (480, 720)))
    view = QWebEngineView(window)
    page = Page(profile, view)
    settings = page.settings()
    settings.setAttribute(QWebEngineSettings.WebAttribute.LocalContentCanAccessRemoteUrls, False)
    settings.setAttribute(QWebEngineSettings.WebAttribute.LocalContentCanAccessFileUrls, False)
    settings.setAttribute(QWebEngineSettings.WebAttribute.PluginsEnabled, False)
    settings.setAttribute(QWebEngineSettings.WebAttribute.DnsPrefetchEnabled, False)
    if html:
        # a static page: no scripts, nothing kept
        settings.setAttribute(QWebEngineSettings.WebAttribute.JavascriptEnabled, False)
        settings.setAttribute(QWebEngineSettings.WebAttribute.JavascriptCanOpenWindows, False)
        settings.setAttribute(QWebEngineSettings.WebAttribute.LocalStorageEnabled, False)
        page.links = True
    if calling:
        # the ringing and the other side are heard without a click first
        settings.setAttribute(QWebEngineSettings.WebAttribute.PlaybackRequiresUserGesture, False)
        page.permissionRequested.connect(grant_media)
    window.page = page
    bridge = Bridge(window)
    channel = QWebChannel(page)
    channel.registerObject('bridge', bridge)
    page.setWebChannel(channel)
    view.setPage(page)
    window.setCentralWidget(view)
    page.loadFinished.connect(lambda ok: emit({'op': 'loaded', 'ok': ok}))
    view.load(QUrl('webxdc://app/index.html' + config.get('query', '')))
    window.show()
    threading.Thread(target=read_emacs, args=(bridge,), daemon=True).start()
    code = app.exec()
    # the page and the profile go before the application
    del view, page
    sys.exit(code)


main()
