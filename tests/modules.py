"""Black-box tests: one executable, arbitrary trusted ASDF modules, real stdio LSP."""
import json
import os
from pathlib import Path
import selectors
import subprocess
import sys
import tempfile
import time
from urllib.parse import unquote, urlsplit

from wire import Peer


SERVER = Path(sys.argv[1]).resolve()
EXTENSIONS = Path(__file__).resolve().parents[1] / 'extensions'
FX = EXTENSIONS / 'fluxion/sextant-fluxion.asd'
KAIROS = EXTENSIONS / 'kairos/sextant-kairos.asd'
URI = 'file:///project/view.lisp'
TEXT = '''(defaction counter :add (self) nil)
(:button :data-on-click "/action/counter/add")
(:button :data-on-click "/action/counter/adx")
(kairos:q :select (?name ?priority) :where ((?p :project/name ?name)))
(format t "ok")
'''


def request(method, params, number=None):
    message = dict(jsonrpc='2.0', method=method, params=params)
    if number is not None:
        message['id'] = number
    body = json.dumps(message).encode()
    return b'Content-Length: %d\r\n\r\n' % len(body) + body


def session(directory, modules, selection=None, text=TEXT):
    options = {} if selection is None else {'sextantExtensions': selection}
    doc = {'uri': URI}
    messages = [
        request('initialize', {'rootUri': 'file:///project', 'initializationOptions': options}, 1),
        request('initialized', {}),
        request('sextant/extensions', {}, 2),
        request('textDocument/didOpen', {'textDocument': dict(doc, text=text, version=1)}),
        request('textDocument/didSave', {'textDocument': doc}),
    ]
    for number, (operation, line, col) in enumerate([
            ('hover', text[:text.index('(format')].count('\n'), 3),
            ('definition', 1, 42), ('definition', 3, 22),
            ('completion', 1, 42), ('hover', 1, 42)], start=3):
        messages.append(request('textDocument/' + operation, {
            'textDocument': doc, 'position': {'line': line, 'character': col}}, number))
    messages.extend([
        request('textDocument/codeAction', {
            'textDocument': doc, 'context': {'diagnostics': []},
            'range': {'start': {'line': 0, 'character': 0},
                      'end': {'line': 0, 'character': 0}}}, 9),
        request('textDocument/didClose', {'textDocument': doc}),
        request('shutdown', {}, 8),
        request('exit', {}),
    ])
    args = [SERVER, '--no-dap', '--no-compile']
    for module in modules:
        args.extend(['--module', module])
    run = subprocess.run(args, cwd=directory, input=b''.join(messages), capture_output=True,
                         env=dict(os.environ, SEXTANT_LOG=str(directory / 'test.log')),
                         timeout=18)
    assert run.returncode == 0, run.stderr.decode()
    data = run.stdout
    replies, diagnostics = {}, []
    while data:
        header, data = data.split(b'\r\n\r\n', 1)
        assert header.startswith(b'Content-Length: '), header
        size = int(header.split(b':')[1])
        msg = json.loads(data[:size])
        data = data[size:]
        assert 'error' not in msg, msg
        if 'id' in msg:
            replies[msg['id']] = msg['result']
        elif msg['method'] == 'textDocument/publishDiagnostics':
            diagnostics.append(msg['params']['diagnostics'])
    assert set(replies) == set(range(1, 10))
    assert 'format' in str(replies[3]).lower(), replies[3]
    assert diagnostics[-1] == []
    return replies, diagnostics[0]


def check_debounce(root):
    # Open two files within one debounce interval. Neither may cancel the other.
    args = [SERVER, '--no-dap', '--no-compile', '--module', KAIROS]
    with subprocess.Popen(args, cwd=root, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                          env=dict(os.environ, SEXTANT_LOG=str(root / 'debounce.log'))) as process:
        process.stdin.write(request('initialize', {}, 1))
        for uri in (URI, 'file:///project/other.lisp'):
            process.stdin.write(request('textDocument/didOpen', {
                'textDocument': dict(uri=uri, text=TEXT, version=1)}))
        process.stdin.flush()
        output = b''
        deadline = time.monotonic() + 10
        with selectors.DefaultSelector() as poll:
            poll.register(process.stdout, selectors.EVENT_READ)
            while output.count(b'unbound-projection') < 2:
                if not poll.select(max(0, deadline - time.monotonic())):
                    break
                chunk = os.read(process.stdout.fileno(), 8192)
                if not chunk:
                    break
                output += chunk
        tail, _ = process.communicate(request('shutdown', {}, 2) + request('exit', {}), timeout=8)
        output += tail
        assert process.returncode == 0 and output.count(b'unbound-projection') == 2, output
        assert URI.encode() in output and b'other.lisp' in output


def check_source_navigation(root):
    """SBCL may ship without sources. Never return an unopenable SYS: URI."""
    symbols = ['mapcar', 'cl:maplist', 'cl:car']
    doc = dict(uri=(root / 'probe #1%.lisp').as_uri())
    text = '\n'.join(symbols) + '\n(defun sextant-test-local () nil)\nsextant-test-local'
    with subprocess.Popen([SERVER, '--no-compile', '--no-dap'], cwd=root,
                          env=dict(os.environ, SEXTANT_LOG=str(root / 'paths.log')),
                          stdin=subprocess.PIPE, stdout=subprocess.PIPE) as process:
        client = Peer(process.stdout, process.stdin)
        client.lsp('initialize', {'capabilities': {}})
        client.lsp('initialized', {}, True)
        client.lsp('textDocument/didOpen', dict(
            textDocument=dict(**doc, languageId='lisp', version=1, text=text)), True)

        def definition(line):
            return client.lsp('textDocument/definition', dict(
                textDocument=doc, position=dict(line=line, character=1)))

        assert definition(4)['uri'] == doc['uri']
        locations = [definition(i) for i in range(len(symbols))]
        for name, location in zip(symbols, locations):
            if location is None:
                continue
            uri = urlsplit(location['uri'])
            assert uri.scheme == 'file' and not uri.netloc and Path(uri.path).is_absolute(), uri
            pos = location['range']['start']
            # SBCL source contains form feeds. LSP does not count them as line breaks.
            line = Path(unquote(uri.path)).read_text().split('\n')[pos['line']]
            assert line[pos['character']:].lower().startswith(name.split(':')[-1]), (name, line)
        if any(locations):
            assert locations[0] and locations[1] and locations[0] != locations[1], locations
        client.lsp('shutdown')
        client.lsp('exit', notify=True)
        assert process.wait(timeout=5) == 0
        print('PASS escaped URI and SBCL navigation:', sum(map(bool, locations)), 'sources available')


with tempfile.TemporaryDirectory() as temp:
    root = Path(temp)
    check_source_navigation(root)
    plain, warnings = session(root, [])
    assert plain[2] == {'available': [], 'active': []}
    assert '/' not in plain[1]['capabilities']['completionProvider']['triggerCharacters']
    assert not warnings and plain[4] is None

    # This system lives outside the repository. Its output and failure must
    # not interfere with the next provider or Common Lisp fallback.
    external = root / 'sextant-probe.asd'
    external.write_text('''(asdf:defsystem "sextant-probe" :depends-on ("sextant/extensions")
                           :components ((:file "probe")))''')
    (root / 'probe.lisp').write_text('''
        (defpackage :probe (:use :cl :sextant.ext))
        (in-package :probe)
        (format t "loading test provider")
        (defclass probe (extension) ())
        (defmethod at-point ((p probe) op uri text line col)
          (format t "testing provider failure") (error "provider failure"))
        (defmethod code-actions ((p probe) uri text range context)
          (list (make-json-object "title" "Provider action" "kind" "refactor")))
        (defmethod stop-extension ((p probe)) (lsp-log "stopped test provider"))
        (register-extension "probe" 'probe)''')
    both, warnings = session(root, [external, FX, KAIROS])
    assert both[2]['active'] == ['probe', 'fluxion', 'kairos']
    assert '/' in both[1]['capabilities']['completionProvider']['triggerCharacters']
    assert both[4]['range']['start']['line'] == 0
    assert both[5]['range']['start'] == {'line': 3, 'character': TEXT.splitlines()[3].rindex('?name')}
    assert both[6]['items'][0]['label'] == 'add'
    assert 'defaction counter :add' in both[7]['contents']
    assert any(item['title'] == 'Provider action' for item in both[9])
    assert [w['code'] for w in warnings] == ['unresolved-action', 'unbound-projection'], warnings
    log = (root / 'test.log').read_text()
    assert 'provider failure' in log and log.count('stopped test provider') == 1

    only, warnings = session(root, [FX, KAIROS], ['kairos', 'kairos', str(external)])
    assert only[2] == {'available': ['fluxion', 'kairos'], 'active': ['kairos']}
    assert [w['source'] for w in warnings] == ['Kairos']
    assert only[4] is None
    off, warnings = session(root, [FX, KAIROS], [])
    assert not off[2]['active'] and not warnings

    _, warnings = session(root, [KAIROS], text=TEXT.splitlines()[4] + '\n' + '''
        ; (kairos:q :select (?fake) :where ((?e :a ?b)))
        (kairos:q-first :select (?a ?b) :where ((1 :a ?a)) :in (?b :as-of tx))
        (kairos:q-all :select (?a) :where ((or (?e :a ?a) (?e :b ?a))))
        (kairos:q :select (?unclosed)''')
    assert not warnings
    bad = subprocess.run([SERVER, '--module', 'relative.asd'], capture_output=True, timeout=8)
    assert bad.returncode == 2 and not bad.stdout
    shadow = root / 'shadow'
    shadow.mkdir()
    (shadow / external.name).write_text('(error "wrong checkout")')
    listed = subprocess.run([SERVER, '--module', external, '--list-extensions'],
                            env=dict(os.environ, CL_SOURCE_REGISTRY=str(shadow) + '//:'),
                            capture_output=True, timeout=10, check=True)
    assert listed.stdout == b'probe\n'
    check_debounce(root)
    print('PASS core, external loading, provider isolation, workspace selection, Fluxion + Kairos')
