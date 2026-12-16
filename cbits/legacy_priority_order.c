#include <stdint.h>
#include <stddef.h>
#include <limits.h>
#ifdef __cplusplus
extern "C" {
#endif
/* Pure scalar, caller buffers only: no globals/heap/scene pointers. */
int rich_priority_order(const int64_t *input,uint32_t n,uint8_t *output) {
 if(!output||n>32||(n&&!input)) return 0;
 int64_t keys[32];uint8_t order[32];uint32_t count=0;
 for(uint32_t i=0;i<n;++i)keys[i]=input[i];
 for(uint32_t i=0;i<n;++i){
  if(keys[i]==INT64_MAX)continue;
  uint32_t at=count;
  while(at&&(keys[order[at-1]]>keys[i]||(keys[order[at-1]]==keys[i]&&order[at-1]>i))){
   order[at]=order[at-1];--at;
  }
  order[at]=(uint8_t)i;++count;
 }
 for(uint32_t i=0;i<33;++i)output[i]=0;
 output[0]=(uint8_t)count;
 for(uint32_t i=0;i<count;++i)output[i+1]=order[i];
 return 1;
}
#ifdef __cplusplus
}
#endif

#include <string.h>
#ifdef __cplusplus
extern "C" {
#endif
/* UUID network bytes are compared lexicographically, exactly as LLUUID Ord.
   Caller buffers only. Validate every capacity BEFORE any output write. */
int rich_priority_order_batch(const int64_t *keys,uint64_t keyCount,
 const uint8_t *uuids,uint64_t uuidBytes,uint32_t pages,uint8_t *output,uint64_t outputBytes){
 const uint64_t nk=(uint64_t)pages*32,nu=(uint64_t)pages*512,no=(uint64_t)pages*33;
 if(keyCount!=nk||uuidBytes!=nu||outputBytes<no||nk>SIZE_MAX/sizeof(int64_t)||
    nu>SIZE_MAX||no>SIZE_MAX||(pages&&(!keys||!uuids||!output)))return 0;
 if(pages){
  const uintptr_t kb=(uintptr_t)keys,ub=(uintptr_t)uuids,ob=(uintptr_t)output;
  const uint64_t kbN=nk*sizeof(int64_t);
  if(kbN>UINTPTR_MAX-kb||nu>UINTPTR_MAX-ub||no>UINTPTR_MAX-ob)return 0;
  if((ob<kb+kbN&&kb<ob+no)||(ob<ub+nu&&ub<ob+no))return 0;
 }
 for(uint32_t c=0;c<pages;++c){
  uint8_t order[32];uint32_t n=0;
  const int64_t *k=keys+(size_t)c*32;const uint8_t *u=uuids+(size_t)c*512;
  for(uint32_t i=0;i<32;++i){
   if(k[i]==INT64_MAX)continue;
   uint32_t at=n;
   while(at){
    uint32_t j=order[at-1];
    int tie=k[j]==k[i]?memcmp(u+j*16,u+i*16,16):0;
    if(k[j]<k[i]||(k[j]==k[i]&&(tie<0||(tie==0&&j<i))))break;
    order[at]=order[at-1];--at;
   }
   order[at]=(uint8_t)i;++n;
  }
  uint8_t *dst=output+(size_t)c*33;
  memset(dst,0,33);dst[0]=(uint8_t)n;
  memcpy(dst+1,order,n);
 }
 return 1;
}
#ifdef __cplusplus
}
#endif
