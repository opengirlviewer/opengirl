#include "joint_recorder.h"
#include <stddef.h>
_Static_assert(sizeof(JRRecord)==384, "record");
_Static_assert(_Alignof(JRRecord)==8, "record alignment");
_Static_assert(offsetof(JRRecord,data)==128, "payload offset");
_Static_assert(sizeof(JRHeader)==640, "header");
_Static_assert(offsetof(JRHeader,stored)==128, "counts");
_Static_assert(offsetof(JRHeader,dropped)==384, "drops");
_Static_assert(sizeof(JRConfig)==128, "configuration");
_Static_assert(sizeof(JRFaultScope)==128, "fault");
_Static_assert(sizeof(JRCapture)==512, "capture");
_Static_assert(offsetof(JRCapture,view)==256, "matrix");
_Static_assert(JR_CAPACITY==16384, "diagnostic capacity");
_Static_assert(JR_RECORD_STORAGE_BYTES==201326592ull, "192MiB records");
_Static_assert(JR_TOTAL_PAYLOAD_BYTES==469762048ull, "448MiB records plus capture reserve");
int joint_c_abi(void){return 0;}
