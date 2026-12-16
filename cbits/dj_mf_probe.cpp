// Public Microsoft Media Foundation API only. No capture, network or settings.
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <mfapi.h>
#include <mferror.h>
#include <mfidl.h>
#include <mftransform.h>
#include <wmcodecdsp.h>
#include <cstdio>
#include <cstdint>

template<class T> struct ComOwner {
    T* p = nullptr;
    ~ComOwner() { if (p) p->Release(); }
    ComOwner() = default;
    ComOwner(const ComOwner&) = delete;
    ComOwner& operator=(const ComOwner&) = delete;
};

static HRESULT negotiate(IMFTransform* encoder, unsigned rate,
                         unsigned channels, unsigned kbps, DWORD* outputBytes) {
    // Choose one of the encoder's own complete output types, including codec
    // data. The documented MP3 encoder requires output before input.
    ComOwner<IMFMediaType> selected;
    for (DWORD i = 0; i < 1024; ++i) {
        ComOwner<IMFMediaType> candidate;
        HRESULT hr = encoder->GetOutputAvailableType(0, i, &candidate.p);
        if (FAILED(hr)) return hr;
        UINT32 r=0, c=0, b=0;
        GUID subtype{};
        if (SUCCEEDED(candidate.p->GetGUID(MF_MT_SUBTYPE, &subtype)) &&
            IsEqualGUID(subtype, MFAudioFormat_MP3) &&
            SUCCEEDED(candidate.p->GetUINT32(MF_MT_AUDIO_SAMPLES_PER_SECOND, &r)) &&
            SUCCEEDED(candidate.p->GetUINT32(MF_MT_AUDIO_NUM_CHANNELS, &c)) &&
            SUCCEEDED(candidate.p->GetUINT32(MF_MT_AUDIO_AVG_BYTES_PER_SECOND, &b)) &&
            r == rate && c == channels && b == kbps * 125) {
            selected.p = candidate.p;
            candidate.p = nullptr;
            break;
        }
    }
    if (!selected.p) return MF_E_INVALIDMEDIATYPE;
    HRESULT hr = encoder->SetOutputType(0, selected.p, 0);
    if (FAILED(hr)) return hr;
    ComOwner<IMFMediaType> input;
    hr = MFCreateMediaType(&input.p);
    if (FAILED(hr)) return hr;
    if (FAILED(hr = input.p->SetGUID(MF_MT_MAJOR_TYPE, MFMediaType_Audio)) ||
        FAILED(hr = input.p->SetGUID(MF_MT_SUBTYPE, MFAudioFormat_PCM)) ||
        FAILED(hr = input.p->SetUINT32(MF_MT_AUDIO_SAMPLES_PER_SECOND, rate)) ||
        FAILED(hr = input.p->SetUINT32(MF_MT_AUDIO_NUM_CHANNELS, channels)) ||
        FAILED(hr = input.p->SetUINT32(MF_MT_AUDIO_BITS_PER_SAMPLE, 16)) ||
        FAILED(hr = input.p->SetUINT32(MF_MT_AUDIO_BLOCK_ALIGNMENT, channels * 2)) ||
        FAILED(hr = input.p->SetUINT32(MF_MT_AUDIO_AVG_BYTES_PER_SECOND, rate * channels * 2)))
        return hr;
    hr = encoder->SetInputType(0, input.p, 0);
    if (FAILED(hr)) return hr;
    MFT_OUTPUT_STREAM_INFO info{};
    hr = encoder->GetOutputStreamInfo(0, &info);
    if (SUCCEEDED(hr)) *outputBytes = info.cbSize;
    return hr;
}

extern "C" int bg_dj_probe_mp3(char* out, unsigned capacity) {
    if (!out || capacity < 512) return 2;
    HRESULT hr = CoInitializeEx(nullptr, COINIT_MULTITHREADED);
    const bool comOwned = SUCCEEDED(hr);
    const char* stage = "CoInitializeEx";
    bool mfOwned = false;
    DWORD outputBytes = 0;
    unsigned build = 0;
    // Read the actual build without compatibility-manifest version masking.
    using VersionFn = LONG (WINAPI*)(OSVERSIONINFOW*);
    HMODULE nt = GetModuleHandleW(L"ntdll.dll");
    auto version = nt ? reinterpret_cast<VersionFn>(GetProcAddress(nt,"RtlGetVersion")) : nullptr;
    OSVERSIONINFOW os{}; os.dwOSVersionInfoSize = sizeof(os);
    if (version && version(&os) == 0) build = os.dwBuildNumber;
    if (SUCCEEDED(hr)) {
        stage = "MFStartup";
        hr = MFStartup(MF_VERSION, MFSTARTUP_LITE);
        mfOwned = SUCCEEDED(hr);
        if (mfOwned) {
            {
                ComOwner<IMFTransform> encoder;
                stage = "MP3 encoder activation";
                hr = CoCreateInstance(CLSID_MP3ACMCodecWrapper, nullptr, CLSCTX_INPROC_SERVER,
                                      IID_PPV_ARGS(&encoder.p));
                if (SUCCEEDED(hr)) {
                    stage = "MP3 48000Hz stereo 128kbps negotiation";
                    hr = negotiate(encoder.p, 48000, 2, 128, &outputBytes);
                    if (SUCCEEDED(hr)) stage = "READY_FORMAT_ONLY";
                }
            } // Release the transform before MFShutdown.
            HRESULT shutdown = MFShutdown();
            if (SUCCEEDED(hr) && FAILED(shutdown)) {hr=shutdown; stage="MFShutdown";}
        }
    }
    if (comOwned) CoUninitialize();
    std::snprintf(out, capacity,
        "{\"stage\":\"%s\",\"hresult\":\"0x%08lx\",\"windowsBuild\":%u,"
        "\"processLoopbackOsEligible\":%s,\"outputBufferBytes\":%lu,"
        "\"captureTested\":false,\"encodingTested\":false,\"receiverDecoded\":false}",
        stage, static_cast<unsigned long>(hr), build,
        build >= 20348 ? "true" : "false", static_cast<unsigned long>(outputBytes));
    return SUCCEEDED(hr) ? 0 : 1;
}
