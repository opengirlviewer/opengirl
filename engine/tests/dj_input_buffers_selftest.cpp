// CPU only. Credentials must never alias any legacy chat/IM input.
#include "../ui_input_buffers.h"
#include <cstdio>
#include <cstring>
int main(){
 UiInputs::Buffers buffers;
 for(unsigned id=35540;id<=35547;++id){
  for(unsigned other=35540;other<=35547;++other)
   if(id!=other && buffers.get(id)==buffers.get(other))return 2;
  for(unsigned legacy=0;legacy<16;++legacy)
   if(buffers.get(id)==buffers.get(legacy))return 3;
  if(buffers.get(id)==buffers.get(31011))return 4;
 }
 std::strcpy(buffers.get(35546),"fake-0000-0000-0000");
 for(unsigned id=0;id<16;++id)if(buffers.get(id)[0])return 5;
 for(unsigned id=35540;id<=35547;++id)
  if(id!=35546 && buffers.get(id)[0])return 6;
 std::puts("DJ_INPUT_ISOLATION_PASS all_fields_distinct_password_not_in_chat");
 return 0;
}
