// Windows audio/encoder boundary. Written from public Microsoft API contracts.
// Used only by the dedicated DJ worker, never linked into the viewer.
// Capture and encoder handles must be used and closed on their creating OS thread.
#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#include <windows.h>
#include <mfapi.h>
#include <mferror.h>
#include <mfidl.h>
#include <mftransform.h>
#include <wmcodecdsp.h>
#include <mmdeviceapi.h>
#include <audioclient.h>
#include <functiondiscoverykeys_devpkey.h>
// Public PKEY_Device_FriendlyName, defined locally for MinGW SDKs without its import symbol.
static const PROPERTYKEY djFriendlyName={{0xa45c254e,0xdf1c,0x4efd,{0x80,0x20,0x67,0xd1,0x46,0xa8,0x50,0xe0}},14};
#include <propsys.h>
#include <cstdio>
#include <cstdint>
#include <cstring>
#include <cmath>
#include <new>
#include <cstdlib>
#include <initializer_list>
#include <algorithm>

template<class T> struct Owner {
    T* p=nullptr;
    ~Owner(){if(p)p->Release();}
    Owner()=default;
    Owner(const Owner&)=delete;
    Owner& operator=(const Owner&)=delete;
};
struct Apartment {
    HRESULT hr=CoInitializeEx(nullptr,COINIT_MULTITHREADED);
    ~Apartment(){if(SUCCEEDED(hr))CoUninitialize();}
};
static DWORD threadId(){return GetCurrentThreadId();}
static wchar_t* wide(const char* s) {
    if(!s)return nullptr;
    int n=MultiByteToWideChar(CP_UTF8,MB_ERR_INVALID_CHARS,s,-1,nullptr,0);
    if(n<=1 || n>32768)return nullptr;
    auto result=static_cast<wchar_t*>(CoTaskMemAlloc(static_cast<size_t>(n)*sizeof(wchar_t)));
    if(!result)return nullptr;
    if(!MultiByteToWideChar(CP_UTF8,MB_ERR_INVALID_CHARS,s,-1,result,n)){CoTaskMemFree(result);return nullptr;}
    return result;
}
struct JsonOut {
    char* out;size_t capacity,used=0;bool good=true;
    void ch(char c){if(used+1<capacity)out[used++]=c;else good=false;}
    void add(const char* s){while(*s)ch(*s++);}
    void quote(const char* s){
        ch('"');
        while(*s){
            unsigned char c=static_cast<unsigned char>(*s++);
            if(c=='"'||c=='\\'){ch('\\');ch(static_cast<char>(c));}
            else if(c<32){char escape[7];std::snprintf(escape,sizeof(escape),"\\u%04x",unsigned(c));add(escape);}
            else ch(static_cast<char>(c));
        }
        ch('"');
    }
    HRESULT finish(){if(capacity)out[used]='\0';return good?S_OK:HRESULT_FROM_WIN32(ERROR_INSUFFICIENT_BUFFER);}
};
extern "C" int bg_dj_endpoints(char* out,unsigned cap){
    if(!out||cap<8)return E_INVALIDARG;
    Apartment apt;if(FAILED(apt.hr))return apt.hr;
    Owner<IMMDeviceEnumerator> e;
    HRESULT hr=CoCreateInstance(__uuidof(MMDeviceEnumerator),nullptr,CLSCTX_INPROC_SERVER,IID_PPV_ARGS(&e.p));
    if(FAILED(hr))return hr;
    JsonOut json{out,cap};json.ch('[');bool first=true;
    for(EDataFlow flow:{eRender,eCapture}){
        Owner<IMMDeviceCollection> devices;
        if(FAILED(hr=e.p->EnumAudioEndpoints(flow,DEVICE_STATE_ACTIVE,&devices.p)))return hr;
        UINT n=0;if(FAILED(hr=devices.p->GetCount(&n)))return hr;
        if(n>256)return HRESULT_FROM_WIN32(ERROR_BUFFER_OVERFLOW);
        for(UINT i=0;i<n;++i){
            Owner<IMMDevice> dev;LPWSTR id=nullptr;
            if(FAILED(hr=devices.p->Item(i,&dev.p)))return hr;
            if(FAILED(hr=dev.p->GetId(&id)))return hr;
            char name[4096];
            int count=WideCharToMultiByte(CP_UTF8,WC_ERR_INVALID_CHARS,id,-1,name,sizeof(name),nullptr,nullptr);
            CoTaskMemFree(id);
            if(!count)return HRESULT_FROM_WIN32(GetLastError());
            if(!first)json.ch(',');first=false;
            json.add("{\"kind\":\"");json.add(flow==eRender?"render":"capture");json.add("\",\"id\":");
            json.quote(name);
            Owner<IPropertyStore> properties;
            PROPVARIANT value;PropVariantInit(&value);
            char friendly[1024]="Audio endpoint";
            if(SUCCEEDED(dev.p->OpenPropertyStore(STGM_READ,&properties.p)) &&
               SUCCEEDED(properties.p->GetValue(djFriendlyName,&value)) &&
               value.vt==VT_LPWSTR && value.pwszVal){
                if(!WideCharToMultiByte(CP_UTF8,0,value.pwszVal,-1,friendly,sizeof(friendly),nullptr,nullptr))
                    std::strcpy(friendly,"Audio endpoint");
            }
            PropVariantClear(&value);
            json.add(",\"name\":");json.quote(friendly);json.ch('}');
        }
    }
    json.ch(']');return json.finish();
}
static HRESULT selectDevice(const char* id,EDataFlow expected,IMMDevice** out){
    auto key=wide(id);if(!key)return E_INVALIDARG;
    Owner<IMMDeviceEnumerator> e;
    HRESULT hr=CoCreateInstance(__uuidof(MMDeviceEnumerator),nullptr,CLSCTX_INPROC_SERVER,IID_PPV_ARGS(&e.p));
    if(FAILED(hr)){CoTaskMemFree(key);return hr;}
    Owner<IMMDevice> dev;
    hr=e.p->GetDevice(key,&dev.p);CoTaskMemFree(key);
    if(FAILED(hr))return hr;
    Owner<IMMEndpoint> endpoint;
    if(FAILED(hr=dev.p->QueryInterface(IID_PPV_ARGS(&endpoint.p))))return hr;
    EDataFlow actual;
    if(FAILED(hr=endpoint.p->GetDataFlow(&actual)))return hr;
    if(actual!=expected)return E_INVALIDARG;
    *out=dev.p;dev.p=nullptr;return S_OK;
}
struct Capture {
    Apartment apartment;
    DWORD thread=threadId();
    Owner<IAudioClient> client;
    Owner<IAudioCaptureClient> capture;
    WAVEFORMATEX* format=nullptr;
    bool running=false,isFloat=false;
    unsigned channels=0,rate=0;
    ~Capture(){
        if(running&&client.p)client.p->Stop();
        if(format)CoTaskMemFree(format);
    }
};
extern "C" int bg_dj_capture_open(const char* endpoint,int loopback,void** out,unsigned* rate,unsigned* channels){
    if(!out||!rate||!channels||(loopback!=0&&loopback!=1))return E_INVALIDARG;
    *out=nullptr;
    void* memory=std::malloc(sizeof(Capture));if(!memory)return E_OUTOFMEMORY;
    auto c=new(memory) Capture;
    HRESULT hr=c->apartment.hr;
    if(SUCCEEDED(hr)){
        Owner<IMMDevice> device;
        hr=selectDevice(endpoint,loopback?eRender:eCapture,&device.p);
        if(SUCCEEDED(hr))hr=device.p->Activate(__uuidof(IAudioClient),CLSCTX_INPROC_SERVER,nullptr,reinterpret_cast<void**>(&c->client.p));
    }
    if(SUCCEEDED(hr))hr=c->client.p->GetMixFormat(&c->format);
    if(SUCCEEDED(hr)){
        auto f=c->format;
        c->channels=f->nChannels;c->rate=f->nSamplesPerSec;
        WORD tag=f->wFormatTag;WORD valid=f->wBitsPerSample;
        if(tag==WAVE_FORMAT_EXTENSIBLE && f->cbSize>=22){
            auto ex=reinterpret_cast<WAVEFORMATEXTENSIBLE*>(f);valid=ex->Samples.wValidBitsPerSample;
            if(IsEqualGUID(ex->SubFormat,MFAudioFormat_Float))tag=WAVE_FORMAT_IEEE_FLOAT;
            else if(IsEqualGUID(ex->SubFormat,MFAudioFormat_PCM))tag=WAVE_FORMAT_PCM;
        }
        c->isFloat=tag==WAVE_FORMAT_IEEE_FLOAT && f->wBitsPerSample==32;
        bool pcm=tag==WAVE_FORMAT_PCM && f->wBitsPerSample==16 && valid==16;
        if(c->channels<1||c->channels>2 || (c->rate!=32000&&c->rate!=44100&&c->rate!=48000) ||
           (!c->isFloat&&!pcm) || f->nBlockAlign!=c->channels*(c->isFloat?4:2))
            hr=AUDCLNT_E_UNSUPPORTED_FORMAT;
    }
    if(SUCCEEDED(hr))hr=c->client.p->Initialize(AUDCLNT_SHAREMODE_SHARED,
        loopback?AUDCLNT_STREAMFLAGS_LOOPBACK:0,1000000,0,c->format,nullptr);
    if(SUCCEEDED(hr))hr=c->client.p->GetService(IID_PPV_ARGS(&c->capture.p));
    if(SUCCEEDED(hr)){hr=c->client.p->Start();c->running=SUCCEEDED(hr);}
    if(FAILED(hr)){c->~Capture();std::free(c);return hr;}
    *rate=c->rate;*channels=c->channels;*out=c;return S_OK;
}
// S_FALSE means no packet. Every acquired buffer is released even on refusal.
// flags are native WASAPI flags; bad floats and clipping are counted separately.
extern "C" int bg_dj_capture_read(void* handle,short* pcm,unsigned capacityFrames,
    unsigned* frames,unsigned* flags,unsigned* clipped,unsigned* nonfinite){
    auto c=static_cast<Capture*>(handle);
    if(!c||c->thread!=threadId()||!pcm||!frames||!flags||!clipped||!nonfinite)return E_INVALIDARG;
    *frames=*flags=*clipped=*nonfinite=0;
    UINT32 packet=0;HRESULT hr=c->capture.p->GetNextPacketSize(&packet);
    if(FAILED(hr))return hr;if(packet==0)return S_FALSE;
    BYTE* data=nullptr;DWORD nativeFlags=0;UINT32 count=0;
    hr=c->capture.p->GetBuffer(&data,&count,&nativeFlags,nullptr,nullptr);
    if(FAILED(hr))return hr;
    *flags=nativeFlags;
    if(count>capacityFrames)hr=HRESULT_FROM_WIN32(ERROR_INSUFFICIENT_BUFFER);
    else{
        size_t samples=static_cast<size_t>(count)*c->channels;
        if(nativeFlags&AUDCLNT_BUFFERFLAGS_SILENT)std::memset(pcm,0,samples*sizeof(short));
        else if(!data)hr=E_POINTER;
        else if(!c->isFloat)std::memcpy(pcm,data,samples*sizeof(short));
        else{
            const auto input=reinterpret_cast<const float*>(data);
            for(size_t i=0;i<samples;++i){
                float x=input[i];
                if(!std::isfinite(x)){++*nonfinite;x=0;}
                if(x>1||x<-1)++*clipped;
                x=std::max(-1.0f,std::min(1.0f,x));
                pcm[i]=static_cast<short>(std::lrint(x*(x<0?32768.0f:32767.0f)));
            }
        }
        if(SUCCEEDED(hr))*frames=count;
    }
    HRESULT release=c->capture.p->ReleaseBuffer(count);
    return FAILED(hr)?hr:release;
}
extern "C" int bg_dj_capture_close(void* handle){
    auto c=static_cast<Capture*>(handle);
    if(!c||c->thread!=threadId())return E_INVALIDARG;
    HRESULT hr=c->running?c->client.p->Stop():S_OK;c->running=false;c->~Capture();std::free(c);return hr;
}

struct Encoder {
    Apartment apartment;
    DWORD thread=threadId();
    bool mf=false,draining=false;
    IMFTransform* transform=nullptr;
    unsigned rate=0,channels=0;
    uint64_t inputFrames=0;
    MFT_OUTPUT_STREAM_INFO info{};
    ~Encoder(){
        if(transform){transform->ProcessMessage(MFT_MESSAGE_NOTIFY_END_STREAMING,0);transform->Release();}
        if(mf)MFShutdown();
    }
};
static HRESULT negotiate(Encoder* e,unsigned rate,unsigned channels,unsigned kbps){
    Owner<IMFMediaType> selected;
    for(DWORD i=0;i<1024;++i){
        Owner<IMFMediaType> t;
        HRESULT hr=e->transform->GetOutputAvailableType(0,i,&t.p);
        if(FAILED(hr))return hr;
        UINT32 r=0,c=0,b=0;GUID sub{};
        if(SUCCEEDED(t.p->GetGUID(MF_MT_SUBTYPE,&sub))&&IsEqualGUID(sub,MFAudioFormat_MP3)&&
           SUCCEEDED(t.p->GetUINT32(MF_MT_AUDIO_SAMPLES_PER_SECOND,&r))&&r==rate&&
           SUCCEEDED(t.p->GetUINT32(MF_MT_AUDIO_NUM_CHANNELS,&c))&&c==channels&&
           SUCCEEDED(t.p->GetUINT32(MF_MT_AUDIO_AVG_BYTES_PER_SECOND,&b))&&b==kbps*125){
            selected.p=t.p;t.p=nullptr;break;
        }
    }
    if(!selected.p)return MF_E_INVALIDMEDIATYPE;
    HRESULT hr=e->transform->SetOutputType(0,selected.p,0);if(FAILED(hr))return hr;
    Owner<IMFMediaType> in;
    if(FAILED(hr=MFCreateMediaType(&in.p)))return hr;
    if(FAILED(hr=in.p->SetGUID(MF_MT_MAJOR_TYPE,MFMediaType_Audio))||
       FAILED(hr=in.p->SetGUID(MF_MT_SUBTYPE,MFAudioFormat_PCM))||
       FAILED(hr=in.p->SetUINT32(MF_MT_AUDIO_SAMPLES_PER_SECOND,rate))||
       FAILED(hr=in.p->SetUINT32(MF_MT_AUDIO_NUM_CHANNELS,channels))||
       FAILED(hr=in.p->SetUINT32(MF_MT_AUDIO_BITS_PER_SAMPLE,16))||
       FAILED(hr=in.p->SetUINT32(MF_MT_AUDIO_BLOCK_ALIGNMENT,channels*2))||
       FAILED(hr=in.p->SetUINT32(MF_MT_AUDIO_AVG_BYTES_PER_SECOND,rate*channels*2)))return hr;
    if(FAILED(hr=e->transform->SetInputType(0,in.p,0)))return hr;
    if(FAILED(hr=e->transform->GetOutputStreamInfo(0,&e->info)))return hr;
    if(FAILED(hr=e->transform->ProcessMessage(MFT_MESSAGE_NOTIFY_BEGIN_STREAMING,0)))return hr;
    return e->transform->ProcessMessage(MFT_MESSAGE_NOTIFY_START_OF_STREAM,0);
}
extern "C" int bg_dj_encoder_open(unsigned rate,unsigned channels,unsigned kbps,void** out,unsigned* outputFlags,unsigned* outputBytes){
    if(!out||!outputFlags||!outputBytes||channels<1||channels>2||
       (rate!=32000&&rate!=44100&&rate!=48000)||kbps<32||kbps>320)return E_INVALIDARG;
    *out=nullptr;
    void* memory=std::malloc(sizeof(Encoder));if(!memory)return E_OUTOFMEMORY;
    auto e=new(memory) Encoder;
    HRESULT hr=e->apartment.hr;
    if(SUCCEEDED(hr)){hr=MFStartup(MF_VERSION,MFSTARTUP_LITE);e->mf=SUCCEEDED(hr);}
    if(SUCCEEDED(hr))hr=CoCreateInstance(CLSID_MP3ACMCodecWrapper,nullptr,CLSCTX_INPROC_SERVER,IID_PPV_ARGS(&e->transform));
    if(SUCCEEDED(hr))hr=negotiate(e,rate,channels,kbps);
    if(FAILED(hr)){e->~Encoder();std::free(e);return hr;}
    e->rate=rate;e->channels=channels;
    *outputFlags=e->info.dwFlags;*outputBytes=e->info.cbSize;*out=e;return S_OK;
}
// S_FALSE = drain available output and retry this SAME input; input not consumed.
extern "C" int bg_dj_encoder_push(void* handle,const unsigned char* data,unsigned bytes){
    auto e=static_cast<Encoder*>(handle);
    if(!e||e->thread!=threadId()||!data||!bytes||bytes>192000||
       bytes%(2*e->channels)||e->draining)return E_INVALIDARG;
    Owner<IMFSample> sample;Owner<IMFMediaBuffer> buffer;
    HRESULT hr=MFCreateSample(&sample.p);if(FAILED(hr))return hr;
    if(FAILED(hr=MFCreateMemoryBuffer(bytes,&buffer.p)))return hr;
    BYTE* dst=nullptr;if(FAILED(hr=buffer.p->Lock(&dst,nullptr,nullptr)))return hr;
    std::memcpy(dst,data,bytes);hr=buffer.p->Unlock();if(FAILED(hr))return hr;
    if(FAILED(hr=buffer.p->SetCurrentLength(bytes))||FAILED(hr=sample.p->AddBuffer(buffer.p)))return hr;
    uint64_t frames=bytes/(2*e->channels);
    LONGLONG start=static_cast<LONGLONG>(e->inputFrames*10000000/e->rate);
    LONGLONG end=static_cast<LONGLONG>((e->inputFrames+frames)*10000000/e->rate);
    if(FAILED(hr=sample.p->SetSampleTime(start))||FAILED(hr=sample.p->SetSampleDuration(end-start)))return hr;
    hr=e->transform->ProcessInput(0,sample.p,0);
    if(hr==MF_E_NOTACCEPTING)return S_FALSE;
    if(SUCCEEDED(hr))e->inputFrames+=frames;
    return hr;
}
// S_FALSE = NEED_MORE_INPUT (or drain complete). No silent stream-type change.
extern "C" int bg_dj_encoder_pull(void* handle,unsigned char* output,unsigned capacity,unsigned* written){
    auto e=static_cast<Encoder*>(handle);
    if(!e||e->thread!=threadId()||!output||!written)return E_INVALIDARG;
    *written=0;
    Owner<IMFSample> supplied;Owner<IMFMediaBuffer> storage;
    MFT_OUTPUT_DATA_BUFFER result{};DWORD status=0;
    HRESULT hr=S_OK;
    if(!(e->info.dwFlags&MFT_OUTPUT_STREAM_PROVIDES_SAMPLES) &&
       !(e->info.dwFlags&MFT_OUTPUT_STREAM_CAN_PROVIDE_SAMPLES)){
        DWORD size=std::max<DWORD>(e->info.cbSize,65536);
        if(size>1024*1024)return HRESULT_FROM_WIN32(ERROR_BUFFER_OVERFLOW);
        if(FAILED(hr=MFCreateSample(&supplied.p)))return hr;
        if(FAILED(hr=MFCreateAlignedMemoryBuffer(size,e->info.cbAlignment,&storage.p)))return hr;
        if(FAILED(hr=supplied.p->AddBuffer(storage.p)))return hr;
        result.pSample=supplied.p;
    }
    hr=e->transform->ProcessOutput(0,1,&result,&status);
    if(result.pEvents)result.pEvents->Release();
    Owner<IMFSample> produced;
    if(result.pSample && result.pSample!=supplied.p)produced.p=result.pSample;
    if(hr==MF_E_TRANSFORM_NEED_MORE_INPUT)return S_FALSE;
    if(FAILED(hr))return hr;
    if((result.dwStatus & MFT_OUTPUT_DATA_BUFFER_NO_SAMPLE)==MFT_OUTPUT_DATA_BUFFER_NO_SAMPLE)return S_OK;
    if(!result.pSample)return E_UNEXPECTED;
    Owner<IMFMediaBuffer> contiguous;
    if(FAILED(hr=result.pSample->ConvertToContiguousBuffer(&contiguous.p)))return hr;
    DWORD length=0;if(FAILED(hr=contiguous.p->GetCurrentLength(&length)))return hr;
    if(length>capacity)return HRESULT_FROM_WIN32(ERROR_INSUFFICIENT_BUFFER);
    BYTE* bytes=nullptr;if(FAILED(hr=contiguous.p->Lock(&bytes,nullptr,nullptr)))return hr;
    if(length)std::memcpy(output,bytes,length);
    hr=contiguous.p->Unlock();if(SUCCEEDED(hr))*written=length;
    return hr;
}
extern "C" int bg_dj_encoder_end(void* handle){
    auto e=static_cast<Encoder*>(handle);
    if(!e||e->thread!=threadId()||e->draining)return E_INVALIDARG;
    HRESULT hr=e->transform->ProcessMessage(MFT_MESSAGE_NOTIFY_END_OF_STREAM,0);
    if(SUCCEEDED(hr))hr=e->transform->ProcessMessage(MFT_MESSAGE_COMMAND_DRAIN,0);
    if(SUCCEEDED(hr))e->draining=true;return hr;
}
extern "C" int bg_dj_encoder_close(void* handle){
    auto e=static_cast<Encoder*>(handle);if(!e||e->thread!=threadId())return E_INVALIDARG;
    e->~Encoder();std::free(e);return S_OK;
}

// Owned qualification signal, rendered only to the caller's explicit endpoint.
// It changes neither endpoint selection nor device/session volume settings.
extern "C" int bg_dj_render_fixture(const char* endpoint,unsigned seconds,unsigned* framesOut){
    if(!framesOut||seconds<1||seconds>3900)return E_INVALIDARG;
    *framesOut=0;
    SYSTEMTIME local{};GetLocalTime(&local);
    unsigned timeOfDay=local.wHour*3600+local.wMinute*60+local.wSecond;
    if(timeOfDay<8*3600 || timeOfDay+seconds>=22*3600)return E_ACCESSDENIED;
    Apartment apt;if(FAILED(apt.hr))return apt.hr;
    Owner<IMMDevice> device;Owner<IAudioClient> client;Owner<IAudioRenderClient> render;
    HRESULT hr=selectDevice(endpoint,eRender,&device.p);
    if(FAILED(hr))return hr;
    if(FAILED(hr=device.p->Activate(__uuidof(IAudioClient),CLSCTX_INPROC_SERVER,nullptr,reinterpret_cast<void**>(&client.p))))return hr;
    WAVEFORMATEX* format=nullptr;
    if(FAILED(hr=client.p->GetMixFormat(&format)))return hr;
    WORD tag=format->wFormatTag,valid=format->wBitsPerSample;
    if(tag==WAVE_FORMAT_EXTENSIBLE && format->cbSize>=22){
        auto ex=reinterpret_cast<WAVEFORMATEXTENSIBLE*>(format);
        valid=ex->Samples.wValidBitsPerSample;
        if(IsEqualGUID(ex->SubFormat,MFAudioFormat_Float))tag=WAVE_FORMAT_IEEE_FLOAT;
        else if(IsEqualGUID(ex->SubFormat,MFAudioFormat_PCM))tag=WAVE_FORMAT_PCM;
    }
    bool floating=tag==WAVE_FORMAT_IEEE_FLOAT && format->wBitsPerSample==32;
    bool pcm=tag==WAVE_FORMAT_PCM && format->wBitsPerSample==16 && valid==16;
    unsigned rate=format->nSamplesPerSec,ch=format->nChannels;
    if(ch<1||ch>2 || (!floating&&!pcm)||format->nBlockAlign!=ch*(floating?4:2))
        hr=AUDCLNT_E_UNSUPPORTED_FORMAT;
    if(SUCCEEDED(hr))hr=client.p->Initialize(AUDCLNT_SHAREMODE_SHARED,0,1000000,0,format,nullptr);
    CoTaskMemFree(format);
    if(FAILED(hr))return hr;
    if(FAILED(hr=client.p->GetService(IID_PPV_ARGS(&render.p))))return hr;
    UINT32 capacity=0;if(FAILED(hr=client.p->GetBufferSize(&capacity)))return hr;
    uint64_t done=0,target=static_cast<uint64_t>(rate)*seconds;
    auto fill=[&](UINT32 count)->HRESULT{
        if(!count)return S_OK;
        BYTE* data=nullptr;HRESULT result=render.p->GetBuffer(count,&data);
        if(FAILED(result))return result;
        for(UINT32 i=0;i<count;++i){
            double t=static_cast<double>(done+i)/rate;
            for(unsigned c=0;c<ch;++c){
                double hz=c?1999.0:997.0,amp=c?229.376:327.68; // peak <= -40dBFS
                double value=std::sin(6.2831853071795864769*hz*t)*amp;
                if(floating)reinterpret_cast<float*>(data)[i*ch+c]=static_cast<float>(value/32768.0);
                else reinterpret_cast<short*>(data)[i*ch+c]=static_cast<short>(std::lrint(value));
            }
        }
        result=render.p->ReleaseBuffer(count,0);
        if(SUCCEEDED(result))done+=count;
        return result;
    };
    hr=fill(static_cast<UINT32>(std::min<uint64_t>(capacity,target)));
    if(FAILED(hr))return hr;
    if(FAILED(hr=client.p->Start()))return hr;
    ULONGLONG deadline=GetTickCount64()+static_cast<ULONGLONG>(seconds)*1000+2000;
    for(;;){
        UINT32 padding=0;
        hr=client.p->GetCurrentPadding(&padding);
        if(FAILED(hr))break;
        if(done==target && padding==0)break;
        if(GetTickCount64()>deadline){hr=HRESULT_FROM_WIN32(ERROR_TIMEOUT);break;}
        if(padding>capacity){hr=E_UNEXPECTED;break;}
        if(done<target){
            hr=fill(static_cast<UINT32>(std::min<uint64_t>(capacity-padding,target-done)));
            if(FAILED(hr))break;
        }
        Sleep(5);
    }
    HRESULT stopped=client.p->Stop();
    *framesOut=static_cast<unsigned>(done);
    return FAILED(hr)?hr:stopped;
}

extern "C" unsigned bg_dj_windows_build(){
    using VersionFn=LONG (WINAPI*)(OSVERSIONINFOW*);
    HMODULE module=GetModuleHandleW(L"ntdll.dll");
    auto version=module?reinterpret_cast<VersionFn>(GetProcAddress(module,"RtlGetVersion")):nullptr;
    OSVERSIONINFOW info{};info.dwOSVersionInfoSize=sizeof(info);
    return version&&version(&info)==0?info.dwBuildNumber:0;
}
