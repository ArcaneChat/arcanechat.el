# arcanechat-qt.py -- records a voice message, takes a photo, or makes
# thumbnails for arcanechat.el, with Qt and no web view.
#
# Started by Emacs as: python arcanechat-qt.py FILE CONFIG-JSON
# With mode record in CONFIG, FILE is where a voice message is recorded to,
# as AAC in .m4a, which every Delta Chat client plays; with mode photo,
# FILE is where a photo from the camera goes, as JPEG, once taken and
# accepted; with mode thumbs, it reads lines with a src and a dst from
# stdin and writes a square thumbnail of each image src to dst.  It talks
# to Emacs over stdin and stdout, one JSON object per line.

import json, os, sys, threading

from PySide6.QtCore import QByteArray, Qt, QUrl
from PySide6.QtWidgets import QApplication

NL = chr(10)


def emit(message):
    sys.stdout.write(json.dumps(message) + NL)
    sys.stdout.flush()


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
    mode = config.get('mode')
    if mode == 'record':
        sys.exit(main_record(path, config))
    if mode == 'photo':
        sys.exit(main_photo(path, config))
    if mode == 'thumbs':
        sys.exit(main_thumbs(config))
    emit({'op': 'error', 'text': 'Unknown mode ' + str(mode)})
    sys.exit(2)


main()
