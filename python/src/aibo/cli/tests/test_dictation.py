import shutil
import subprocess
from unittest import IsolatedAsyncioTestCase, TestCase, skipUnless
from unittest.mock import AsyncMock, patch

import httpx

from aibo.cli import dictation


class RecorderTests(TestCase):
    @skipUnless(shutil.which("powershell.exe"), "Requires Windows PowerShell")
    def test_await_winrt_action_without_microphone(self) -> None:
        script = (
            dictation.WINRT
            + """
$path = [IO.Path]::GetTempFileName()
try {
    Await ([Windows.Storage.PathIO, Windows.Storage, ContentType=WindowsRuntime]::WriteTextAsync($path, 'done'))
    [IO.File]::ReadAllText($path)
} finally {
    [IO.File]::Delete($path)
}
"""
        )
        output = subprocess.check_output(
            ["powershell.exe", "-NoProfile", "-NonInteractive", "-Command", script],
            timeout=10,
        )
        self.assertEqual(output.strip(), b"done")


class DictationTests(IsolatedAsyncioTestCase):
    def setUp(self) -> None:
        self.codex = AsyncMock()
        self.enterContext(
            patch.object(dictation, "CodexAppServer", return_value=self.codex)
        )
        self.codex.call.side_effect = [
            {"requirements": None},
            {"authMethod": "chatgpt", "authToken": "test-token"},
        ]
        self.backend = AsyncMock()
        client = httpx.AsyncClient(transport=httpx.MockTransport(self.backend))
        self.enterContext(patch.object(httpx, "AsyncClient", return_value=client))

    async def test_clip_transcription(self) -> None:
        self.backend.return_value = httpx.Response(200, json={"text": "Hello"})
        clip = b"\x00\x80\xff\r\n"
        self.assertEqual(await dictation.transcribe(clip), "Hello")
        self.codex.call.assert_awaited_with("getAuthStatus", {"includeToken": True})
        self.codex.shutdown.assert_awaited_once()
        self.backend.assert_awaited_once()
        assert self.backend.await_args is not None
        request = self.backend.await_args.args[0]
        self.assertEqual(request.method, "POST")
        self.assertEqual(str(request.url), "https://chatgpt.com/backend-api/transcribe")
        self.assertEqual(request.headers["authorization"], "Bearer test-token")
        self.assertIn(b'name="file"; filename="audio.m4a"', request.content)
        self.assertIn(b"Content-Type: audio/mp4\r\n\r\n" + clip, request.content)

    async def test_managed_opt_out(self) -> None:
        self.codex.call.side_effect = [
            {"requirements": {"featureRequirements": {"in_app_dictation": False}}}
        ]
        with self.assertRaisesRegex(SystemExit, "disabled"):
            await dictation.transcribe(b"audio")
        self.codex.shutdown.assert_awaited_once()
        self.backend.assert_not_awaited()

    async def test_no_chatgpt_login(self) -> None:
        self.codex.call.side_effect = [
            {"requirements": None},
            {"authMethod": "apikey", "authToken": "wrong-kind"},
        ]
        with self.assertRaisesRegex(SystemExit, "Sign in"):
            await dictation.transcribe(b"audio")
        self.backend.assert_not_awaited()

    async def test_redirect_is_not_followed(self) -> None:
        self.backend.return_value = httpx.Response(
            307, headers={"location": "https://other.invalid/"}
        )
        with self.assertRaisesRegex(SystemExit, "HTTP 307"):
            await dictation.transcribe(b"audio")
        self.backend.assert_awaited_once()
