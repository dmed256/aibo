"""
Record one clip in memory and transcribe it using the local Codex login.
"""

import asyncio
import subprocess
import sys

import httpx

from aibo.bouncer.codex import AppServerError, CodexAppServer
from aibo.common.constants import Env

WINRT = """
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Runtime.WindowsRuntime
# PowerShell sees a COM object and cannot infer the IAsyncAction overload.
$actionType = [Windows.Foundation.IAsyncAction, Windows.Foundation, ContentType=WindowsRuntime]
$asTask = [System.WindowsRuntimeSystemExtensions].GetMethod('AsTask', [type[]]@($actionType))
function Await($action) {
    $null = $asTask.Invoke($null, @($action)).GetAwaiter().GetResult()
}
"""

RECORDER = (
    WINRT
    + """
$capture = [Windows.Media.Capture.MediaCapture, Windows.Media.Capture, ContentType=WindowsRuntime]::new()
$settings = [Windows.Media.Capture.MediaCaptureInitializationSettings, Windows.Media.Capture, ContentType=WindowsRuntime]::new()
$settings.StreamingCaptureMode = 'Audio'
$profile = [Windows.Media.MediaProperties.MediaEncodingProfile, Windows.Media, ContentType=WindowsRuntime]::CreateM4a('Auto')
$audio = [Windows.Storage.Streams.InMemoryRandomAccessStream, Windows.Storage.Streams, ContentType=WindowsRuntime]::new()
try {
    Await ($capture.InitializeAsync($settings))
    Await ($capture.StartRecordToStreamAsync($profile, $audio))
    [Console]::Error.WriteLine('READY')
    $stop = [Console]::ReadLine()
    Await ($capture.StopRecordAsync())
    if ($stop -eq 'stop') {
        $audio.Seek(0)
        [System.IO.WindowsRuntimeStreamExtensions]::AsStreamForRead($audio).CopyTo([Console]::OpenStandardOutput())
    }
} finally {
    $capture.Dispose()
    $audio.Dispose()
}
"""
)


def main() -> None:
    recording = subprocess.run(
        ["powershell.exe", "-NoProfile", "-NonInteractive", "-Command", RECORDER],
        stdout=subprocess.PIPE,
    )
    if recording.returncode or not recording.stdout:
        sys.exit("No recording. Check Windows microphone access.")
    try:
        text = asyncio.run(transcribe(recording.stdout))
    except (AppServerError, TimeoutError, httpx.RequestError) as error:
        sys.exit(f"Could not reach Codex transcription: {error}")
    print(text)


async def transcribe(audio: bytes) -> str:
    codex = CodexAppServer(Env.get().CODEX_COMMAND)
    try:
        await codex.start()
        policy = await codex.call("configRequirements/read")
        if policy["requirements"]:
            features = policy["requirements"]["featureRequirements"]
            if features and features.get("in_app_dictation") is False:
                sys.exit("Dictation is disabled by Codex requirements.")
        auth = await codex.call("getAuthStatus", {"includeToken": True})
    finally:
        await codex.shutdown()
    if auth["authMethod"] != "chatgpt" or not auth["authToken"]:
        sys.exit("Sign in to Codex with ChatGPT to use dictation.")

    async with httpx.AsyncClient(timeout=30, follow_redirects=False) as client:
        response = await client.post(
            "https://chatgpt.com/backend-api/transcribe",
            headers={"Authorization": f"Bearer {auth['authToken']}"},
            files={"file": ("audio.m4a", audio, "audio/mp4")},
        )
    if not response.is_success:
        sys.exit(f"ChatGPT transcription failed (HTTP {response.status_code}).")
    text = response.json()["text"]
    if not isinstance(text, str):
        sys.exit("Invalid transcription response.")
    return text


if __name__ == "__main__":
    main()
