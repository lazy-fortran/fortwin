/* Native event and bitmap surfaces. Layout, painting and interaction stay in Fortran. */
#if defined(_WIN32) || defined(__APPLE__)
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
typedef struct {
    int kind, button, key, codepoint, mods, repeated;
    float x, y, wheel_x, wheel_y, pinch;
    char text[64];
} fw_event_t;
/* A rectangle of R G B A as the system's B G R A, without transparency. */
static void copy_area(unsigned char *to,size_t to_row,const unsigned char *from,size_t from_row,
                      int x,int y,int width,int height) {
    for(int j=y;j<y+height;++j) {
        const unsigned char *in=from+j*from_row+4*(size_t)x;unsigned char *out=to+j*to_row+4*(size_t)x;
        for(int i=0;i<width;++i) {
            uint32_t v;memcpy(&v,in+4*(size_t)i,4);
            v=0xff000000u|(v&0xffu)<<16|(v&0xff00u)|(v>>16&0xffu);
            memcpy(out+4*(size_t)i,&v,4);
        }
    }
}
#endif
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <windowsx.h>
#include <shellapi.h>
/* files dropped on a window, for fw_pop_open_file */
static char *dropped[64];
static int dropped_head, dropped_tail;
static void push_dropped(const char *path) {
    if(!path || !*path)return;
    int next=(dropped_tail+1)%64;if(next==dropped_head)return;
    char *copy=_strdup(path);if(!copy)return;
    dropped[dropped_tail]=copy;dropped_tail=next;
}
typedef struct {
    HWND window;
    fw_event_t events[2048]; int head, tail;
    unsigned char *pixels; int width, height;
    wchar_t high;
    int cursor;
    /* the frame's style and place before full screen, or style 0 */
    LONG_PTR windowed_style; WINDOWPLACEMENT windowed;
} fw_window;
static HCURSOR win32_cursor(int kind) {
    LPCWSTR id;
    switch (kind) {
    case 1: id = MAKEINTRESOURCEW(32513); break; /* IDC_IBEAM */
    case 2: id = MAKEINTRESOURCEW(32649); break; /* IDC_HAND */
    case 3: id = MAKEINTRESOURCEW(32515); break; /* IDC_CROSS */
    case 4: id = MAKEINTRESOURCEW(32646); break; /* IDC_SIZEALL */
    case 5: id = MAKEINTRESOURCEW(32644); break; /* IDC_SIZEWE */
    case 6: id = MAKEINTRESOURCEW(32645); break; /* IDC_SIZENS */
    default: id = MAKEINTRESOURCEW(32512); break; /* IDC_ARROW */
    }
    return LoadCursorW(NULL, id);
}
static HANDLE wake_event;
static void push(fw_window *w, fw_event_t e) {
    int next = (w->tail + 1) % 2048;
    if (next == w->head) return;
    w->events[w->tail] = e; w->tail = next;
}
static wchar_t *wide(const char *text) {
    int n = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, text, -1, NULL, 0);
    wchar_t *s = n ? malloc((size_t)n * sizeof *s) : NULL;
    if (s) MultiByteToWideChar(CP_UTF8, 0, text, -1, s, n);
    return s;
}
int fw_mods(void) {
    return ((GetKeyState(VK_SHIFT) & 0x8000) ? 1 : 0) |
           ((GetKeyState(VK_CONTROL) & 0x8000) ? 2 : 0) |
           ((GetKeyState(VK_MENU) & 0x8000) ? 4 : 0) |
           (((GetKeyState(VK_LWIN)|GetKeyState(VK_RWIN)) & 0x8000) ? 8 : 0);
}
static int named(WPARAM k) {
    switch (k) {
    case VK_RETURN: return 1; case VK_ESCAPE: return 2; case VK_BACK: return 3;
    case VK_TAB: return 4; case VK_SPACE: return 5; case VK_DELETE: return 6;
    case VK_RIGHT: return 7; case VK_LEFT: return 8; case VK_DOWN: return 9;
    case VK_UP: return 10; case VK_HOME: return 11; case VK_END: return 12;
    case VK_PRIOR: return 13; case VK_NEXT: return 14; case VK_INSERT: return 15;
    default: return k >= VK_F1 && k <= VK_F24 ? 21 + (int)k - VK_F1 : 0;
    }
}
static void paint(fw_window *w, HDC dc) {
    if (!w->pixels) return;
    typedef int (WINAPI *stretch_t)(HDC,int,int,int,int,int,int,int,int,const void *,const BITMAPINFO *,UINT,DWORD);
    static stretch_t stretch;
    if (!stretch) stretch = (stretch_t)GetProcAddress(LoadLibraryW(L"gdi32.dll"), "StretchDIBits");
    if (!stretch) return;
    BITMAPINFO info; memset(&info, 0, sizeof info);
    info.bmiHeader.biSize = sizeof info.bmiHeader;
    info.bmiHeader.biWidth = w->width; info.bmiHeader.biHeight = -w->height;
    info.bmiHeader.biPlanes = 1; info.bmiHeader.biBitCount = 32;
    info.bmiHeader.biCompression = BI_RGB;
    RECT r; GetClientRect(w->window, &r);
    stretch(dc, 0,0,r.right,r.bottom,0,0,w->width,w->height,w->pixels,&info,DIB_RGB_COLORS,SRCCOPY);
}
static LRESULT CALLBACK procedure(HWND hwnd, UINT msg, WPARAM a, LPARAM b) {
    fw_window *w = (fw_window *)GetWindowLongPtrW(hwnd, GWLP_USERDATA);
    if (msg == WM_NCCREATE) {
        w = ((CREATESTRUCTW *)b)->lpCreateParams;
        w->window = hwnd;
        SetWindowLongPtrW(hwnd, GWLP_USERDATA, (LONG_PTR)w);
    }
    if (!w) return DefWindowProcW(hwnd,msg,a,b);
    fw_event_t e; memset(&e,0,sizeof e); e.mods = fw_mods();
    switch (msg) {
    case WM_CLOSE: e.kind=1; push(w,e); return 0;
    case WM_SIZE: e.kind=2; push(w,e); return 0;
    case WM_PAINT: {
        PAINTSTRUCT p; HDC dc = BeginPaint(hwnd,&p); paint(w,dc); EndPaint(hwnd,&p); return 0;
    }
    case WM_ERASEBKGND: return 1;
    case WM_MOUSEMOVE: {
        e.kind=4; e.x=GET_X_LPARAM(b); e.y=GET_Y_LPARAM(b);
        TRACKMOUSEEVENT tracking={sizeof tracking,TME_LEAVE,hwnd,0}; TrackMouseEvent(&tracking);
        break;
    }
    case WM_MOUSELEAVE: e.kind=11; break;
    case WM_LBUTTONDOWN: case WM_MBUTTONDOWN: case WM_RBUTTONDOWN:
    case WM_LBUTTONUP: case WM_MBUTTONUP: case WM_RBUTTONUP:
        e.kind = (msg == WM_LBUTTONDOWN || msg == WM_MBUTTONDOWN || msg == WM_RBUTTONDOWN) ? 5 : 6;
        e.button = (msg == WM_LBUTTONDOWN || msg == WM_LBUTTONUP) ? 1 :
                   (msg == WM_MBUTTONDOWN || msg == WM_MBUTTONUP) ? 2 : 3;
        e.x=GET_X_LPARAM(b); e.y=GET_Y_LPARAM(b);
        if(e.kind==5) { SetFocus(hwnd); SetCapture(hwnd); } else ReleaseCapture();
        break;
    case WM_MOUSEWHEEL: case WM_MOUSEHWHEEL: {
        POINT p={GET_X_LPARAM(b),GET_Y_LPARAM(b)}; ScreenToClient(hwnd,&p);
        e.x=p.x; e.y=p.y; e.kind=7;
        if(msg==WM_MOUSEWHEEL) e.wheel_y=(float)GET_WHEEL_DELTA_WPARAM(a)/WHEEL_DELTA;
        else e.wheel_x=(float)GET_WHEEL_DELTA_WPARAM(a)/WHEEL_DELTA;
        break;
    }
    case WM_KEYDOWN: case WM_SYSKEYDOWN: case WM_KEYUP: case WM_SYSKEYUP:
        e.kind=(msg==WM_KEYDOWN || msg==WM_SYSKEYDOWN)?8:9;
        e.key=named(a); e.repeated=!!(b & ((LPARAM)1<<30));
        e.codepoint=(a>='A' && a<='Z')?(int)a+32:((a>=32 && a<=126)?(int)a:0);
        break;
    case WM_CHAR: {
        wchar_t chars[3]={(wchar_t)a,0,0};
        if(a>=0xd800 && a<=0xdbff) {w->high=(wchar_t)a; return 0;}
        if(a>=0xdc00 && a<=0xdfff && w->high) {chars[0]=w->high; chars[1]=(wchar_t)a; w->high=0;}
        if(a<32 || a==127) return 0;
        e.kind=10; WideCharToMultiByte(CP_UTF8,0,chars,-1,e.text,sizeof e.text,NULL,NULL);
        break;
    }
    case WM_DROPFILES: {
        HDROP drop=(HDROP)a; UINT n=DragQueryFileW(drop,0xFFFFFFFF,NULL,0);
        for(UINT k=0;k<n;k++) {
            wchar_t name[4096]; char utf8[4*4096];
            if(!DragQueryFileW(drop,k,name,4096)) continue;
            if(WideCharToMultiByte(CP_UTF8,0,name,-1,utf8,(int)sizeof utf8,NULL,NULL)>0) push_dropped(utf8);
        }
        DragFinish(drop); return 0;
    }
    case WM_SETFOCUS: e.kind=12; break;
    case WM_KILLFOCUS: e.kind=13; break;
    case WM_SETCURSOR:
        if (LOWORD(b) == HTCLIENT) { SetCursor(win32_cursor(w->cursor)); return TRUE; }
        return DefWindowProcW(hwnd,msg,a,b);
    default: return DefWindowProcW(hwnd,msg,a,b);
    }
    push(w,e); return 0;
}
void *fw_open(const char *title, int width, int height) {
    SetProcessDPIAware();
    WNDCLASSW c; memset(&c,0,sizeof c); c.lpfnWndProc=procedure;
    c.hInstance=GetModuleHandleW(NULL); c.lpszClassName=L"Fortwin";
    c.hCursor=LoadCursorW(NULL,MAKEINTRESOURCEW(32512)); RegisterClassW(&c);
    fw_window *w=calloc(1,sizeof *w); wchar_t *name=wide(title);
    if(!w || !name) {free(w);free(name);return NULL;}
    RECT r={0,0,width,height}; AdjustWindowRect(&r,WS_OVERLAPPEDWINDOW,FALSE);
    HWND hwnd=CreateWindowExW(0,L"Fortwin",name,WS_OVERLAPPEDWINDOW,CW_USEDEFAULT,CW_USEDEFAULT,
        r.right-r.left,r.bottom-r.top,NULL,NULL,c.hInstance,w); free(name);
    if(!hwnd) {free(w);return NULL;}
    DragAcceptFiles(hwnd,TRUE); /* files dropped from Explorer */
    if(!wake_event) wake_event=CreateEventW(NULL,FALSE,FALSE,NULL);
    return w;
}
void fw_close(void *p) { fw_window *w=p; DestroyWindow(w->window); free(w->pixels); free(w); }
int fw_event(void *p, fw_event_t *e) {
    fw_window *w=p; MSG m;
    while(PeekMessageW(&m,NULL,0,0,PM_REMOVE)) {TranslateMessage(&m); DispatchMessageW(&m);}
    if(w->head==w->tail) return 0;
    *e=w->events[w->head];w->head=(w->head+1)%2048;return 1;
}
void fw_info(void *p,int *width,int *height,float *scale) {
    fw_window *w=p;RECT r;GetClientRect(w->window,&r);*width=r.right;*height=r.bottom;
    typedef UINT (WINAPI *dpi_t)(HWND); static dpi_t dpi;
    if(!dpi) dpi=(dpi_t)GetProcAddress(GetModuleHandleW(L"user32.dll"),"GetDpiForWindow");
    *scale=dpi?(float)dpi(w->window)/96:1;
}
void fw_wait(void *p,int ms) {
    fw_window *w=p;if(w->head!=w->tail)return;
    MsgWaitForMultipleObjectsEx(1,&wake_event,ms<0?INFINITE:(DWORD)ms,QS_ALLINPUT,MWMO_INPUTAVAILABLE);
}
void *fw_handle(void *p) {return p ? ((fw_window*)p)->window : NULL;}
void *fw_metal_layer(void *p) {(void)p;return NULL;}
void fw_wake(void) {if(wake_event)SetEvent(wake_event);}
void fw_title(void *p,const char *text) {wchar_t *s=wide(text);if(s){SetWindowTextW(((fw_window*)p)->window,s);free(s);}}
void fw_size(void *p,int width,int height) {RECT r={0,0,width,height};AdjustWindowRect(&r,WS_OVERLAPPEDWINDOW,FALSE);SetWindowPos(((fw_window*)p)->window,NULL,0,0,r.right-r.left,r.bottom-r.top,SWP_NOMOVE|SWP_NOZORDER);}
void fw_visible(void *p,int visible) {ShowWindow(((fw_window*)p)->window,visible?SW_SHOW:SW_HIDE);}
void fw_maximize(void *p) {ShowWindow(((fw_window*)p)->window,SW_MAXIMIZE);}
/* Full screen as Windows has none of its own: a frameless popup over the
 * monitor, the frame and place restored afterwards. */
void fw_fullscreen(void *p,int on) {
    fw_window *w=p; HWND h=w->window;
    if(on && !w->windowed_style) {
        MONITORINFO mi={sizeof mi};
        w->windowed.length=sizeof w->windowed;
        if(!GetWindowPlacement(h,&w->windowed)||!GetMonitorInfoW(MonitorFromWindow(h,MONITOR_DEFAULTTONEAREST),&mi))return;
        w->windowed_style=GetWindowLongPtrW(h,GWL_STYLE);
        SetWindowLongPtrW(h,GWL_STYLE,(w->windowed_style&~WS_OVERLAPPEDWINDOW)|WS_POPUP);
        SetWindowPos(h,HWND_TOP,mi.rcMonitor.left,mi.rcMonitor.top,mi.rcMonitor.right-mi.rcMonitor.left,
            mi.rcMonitor.bottom-mi.rcMonitor.top,SWP_NOOWNERZORDER|SWP_FRAMECHANGED);
    } else if(!on && w->windowed_style) {
        SetWindowLongPtrW(h,GWL_STYLE,w->windowed_style);
        SetWindowPlacement(h,&w->windowed);
        SetWindowPos(h,NULL,0,0,0,0,SWP_NOMOVE|SWP_NOSIZE|SWP_NOZORDER|SWP_NOOWNERZORDER|SWP_FRAMECHANGED);
        w->windowed_style=0;
    }
}
void fw_cursor(void *p,int kind) {
    fw_window *w=p; if(!w)return;
    if(kind<0||kind>6)kind=0;
    if(w->cursor==kind)return;
    w->cursor=kind;
    POINT pt; RECT r;
    if(GetCursorPos(&pt) && ScreenToClient(w->window,&pt) && GetClientRect(w->window,&r) && PtInRect(&r,pt))
        SetCursor(win32_cursor(kind));
}
void fw_present(void *p,const unsigned char *rgba,int width,int height,const int *areas,int count) {
    fw_window *w=p;const int all[4]={0,0,width,height};
    if(width<1 || height<1){free(w->pixels);w->pixels=NULL;w->width=w->height=0;return;}
    if(!w->pixels || w->width!=width || w->height!=height) {
        unsigned char *next=realloc(w->pixels,(size_t)width*height*4);if(!next)return;
        w->pixels=next;w->width=width;w->height=height;count=-1;
    }
    RECT client;GetClientRect(w->window,&client);
    if(count<0){areas=all;count=1;}
    for(int k=0;k<count;++k) {
        const int *a=areas+4*k;RECT r={a[0],a[1],a[0]+a[2],a[1]+a[3]};
        copy_area(w->pixels,(size_t)width*4,rgba,(size_t)width*4,a[0],a[1],a[2],a[3]);
        /* between a resize and the next frame the picture is stretched */
        InvalidateRect(w->window,client.right==width && client.bottom==height?&r:NULL,FALSE);
    }
    UpdateWindow(w->window);
}
void fw_clipboard_set(const char *text) {
    wchar_t *s=wide(text);if(!s)return;
    size_t n=(wcslen(s)+1)*sizeof *s;HGLOBAL mem=GlobalAlloc(GMEM_MOVEABLE,n);
    if(!mem){free(s);return;}void *data=GlobalLock(mem);memcpy(data,s,n);GlobalUnlock(mem);free(s);
    if(OpenClipboard(NULL)){EmptyClipboard();if(SetClipboardData(CF_UNICODETEXT,mem))mem=NULL;CloseClipboard();}
    if(mem)GlobalFree(mem);
}
int fw_clipboard_get(char *text,int capacity) {
    int n=0;if(!OpenClipboard(NULL))return 0;
    HANDLE mem=GetClipboardData(CF_UNICODETEXT);
    if(mem){const wchar_t *s=GlobalLock(mem);if(s){n=WideCharToMultiByte(CP_UTF8,0,s,-1,NULL,0,NULL,NULL);if(capacity>=n)WideCharToMultiByte(CP_UTF8,0,s,-1,text,capacity,NULL,NULL);GlobalUnlock(mem);}}
    CloseClipboard();return n>0?n-1:0;
}
double fw_time(void) {LARGE_INTEGER t,f;QueryPerformanceCounter(&t);QueryPerformanceFrequency(&f);return (double)t.QuadPart/f.QuadPart;}
#endif
#ifdef __APPLE__
#include <dlfcn.h>
#include <time.h>
typedef void *id;
typedef void *sel_t;
typedef struct { double x,y; } point_t;
typedef struct { double width,height; } size_t2;
typedef struct { point_t origin; size_t2 size; } rect_t;
static id (*get_class)(const char *);
static sel_t (*selector)(const char *);
static void *message;
#define S(s) selector(s)
#define M0(o,s) ((id(*)(id,sel_t))message)(o,S(s))
#define M1(o,s,a) ((id(*)(id,sel_t,id))message)(o,S(s),a)
#define V0(o,s) ((void(*)(id,sel_t))message)(o,S(s))
#define V1(o,s,a) ((void(*)(id,sel_t,id))message)(o,S(s),a)
#define B0(o,s) ((signed char(*)(id,sel_t))message)(o,S(s))
#define B1(o,s,a) ((void(*)(id,sel_t,signed char))message)(o,S(s),a)
#define L0(o,s) ((unsigned long(*)(id,sel_t))message)(o,S(s))
#define B1R(o,s,a) ((signed char(*)(id,sel_t,id))message)(o,S(s),a)
#define D0(o,s) ((double(*)(id,sel_t))message)(o,S(s))
static id app, mode, delegate_class, app_delegate_class, app_delegate;
static char *open_files[64];
static int open_head, open_tail;
static void push_open_file(const char *path) {
    if(!path || !*path)return;
    int next=(open_tail+1)%64;if(next==open_head)return;
    char *copy=strdup(path);if(!copy)return;
    open_files[open_tail]=copy;open_tail=next;
}
int fw_pop_open_file(char *out,int capacity) {
    if(open_head==open_tail)return 0;
    char *s=open_files[open_head];open_files[open_head]=NULL;open_head=(open_head+1)%64;
    size_t n=strlen(s);
    if(capacity>(int)n)memcpy(out,s,n+1);
    else if(capacity>0){memcpy(out,s,(size_t)capacity-1);out[capacity-1]=0;}
    free(s);
    return (int)n;
}
enum { SURFACES=3, STRIP=32 };
/* One buffer of the window's picture, and for every strip of STRIP lines
 * which columns are older in it than in the newest frame. */
typedef struct { void *memory; int *from,*to; } fw_surface;
typedef struct fw_window {
    id window, view, delegate, metal;
    char *menu_spec;
    fw_event_t events[2048]; int head,tail;
    int cursor, inside;
    fw_surface surfaces[SURFACES]; int width,height,shown;
    struct fw_window *next;
} fw_window;
static void apply_cursor(int kind) {
    id cls=get_class("NSCursor");
    if(!cls)return;
    const char *sel;
    switch(kind){
    case 1: sel="IBeamCursor"; break;
    case 2: sel="pointingHandCursor"; break;
    case 3: sel="crosshairCursor"; break;
    case 4: sel="openHandCursor"; break;
    case 5: sel="resizeLeftRightCursor"; break;
    case 6: sel="resizeUpDownCursor"; break;
    default: sel="arrowCursor"; break;
    }
    id pool=M0(get_class("NSAutoreleasePool"),"new");
    id cur=M0(cls,sel);
    if(cur)V0(cur,"set");
    V0(pool,"drain");
}
static fw_window *windows;
void *fw_handle(void *p) {return p ? ((fw_window*)p)->window : NULL;}
/* A view under the application's own views whose layer is a CAMetalLayer
 * for the GPU to draw the window into; it leaves the pointer to the view
 * under it and is see-through where nothing is drawn. */
static rect_t bounds(id o, const char *sel);
static id metal_backing(id self,sel_t sel){(void)self;(void)sel;return M0(get_class("CAMetalLayer"),"layer");}
static id metal_hit(id self,sel_t sel,point_t p){(void)self;(void)sel;(void)p;return NULL;}
void *fw_metal_layer(void *p) {
    fw_window *w=p;if(!w)return NULL;
    if(!w->metal) {
        static id cls;
        if(!get_class("CAMetalLayer"))return NULL;
        if(!cls) {
            id (*allocate)(id,const char*,size_t)=dlsym(RTLD_DEFAULT,"objc_allocateClassPair");
            void (*register_class)(id)=dlsym(RTLD_DEFAULT,"objc_registerClassPair");
            signed char (*add)(id,sel_t,void*,const char*)=dlsym(RTLD_DEFAULT,"class_addMethod");
            cls=allocate(get_class("NSView"),"FortwinMetalView",0);
            add(cls,S("makeBackingLayer"),(void*)metal_backing,"@@:");
            add(cls,S("hitTest:"),(void*)metal_hit,"@@:{CGPoint=dd}");
            register_class(cls);
        }
        rect_t r=bounds(w->view,"bounds");
        w->metal=((id(*)(id,sel_t,rect_t))message)(M0(cls,"alloc"),S("initWithFrame:"),r);
        if(!w->metal)return NULL;
        B1(w->metal,"setWantsLayer:",1);
        ((void(*)(id,sel_t,unsigned long))message)(w->metal,S("setAutoresizingMask:"),18ul);
        ((void(*)(id,sel_t,id,long,id))message)(w->view,S("addSubview:positioned:relativeTo:"),w->metal,-1,NULL);
        id layer=M0(w->metal,"layer");
        B1(layer,"setOpaque:",0);
        ((void(*)(id,sel_t,double))message)(layer,S("setContentsScale:"),D0(w->window,"backingScaleFactor"));
    }
    return M0(w->metal,"layer");
}
static id held_event;
static id string(const char *s) {return M1(get_class("NSString"),"stringWithUTF8String:",(id)s);}
void fw_wake(void);
static rect_t bounds(id o, const char *sel) {
#ifdef __x86_64__
    rect_t r; void *fn=dlsym(RTLD_DEFAULT,"objc_msgSend_stret");
    ((void(*)(rect_t*,id,sel_t))fn)(&r,o,S(sel));return r;
#else
    return ((rect_t(*)(id,sel_t))message)(o,S(sel));
#endif
}
static void push(fw_window *w,fw_event_t e) {
    if(w->head!=w->tail) {
        int prev=(w->tail+2047)%2048;
        fw_event_t *p=&w->events[prev];
        if(e.kind==7 && p->kind==7 && p->mods==e.mods) {
            p->wheel_x+=e.wheel_x;p->wheel_y+=e.wheel_y;p->x=e.x;p->y=e.y;return;
        }
        if(e.kind==4 && p->kind==4 && p->mods==e.mods) {
            p->x=e.x;p->y=e.y;return;
        }
        if(e.kind==15 && p->kind==15 && p->mods==e.mods) {
            p->pinch*=e.pinch;p->x=e.x;p->y=e.y;return;
        }
    }
    int next=(w->tail+1)%2048;if(next==w->head)return;
    w->events[w->tail]=e;w->tail=next;
}
static fw_window *find_window(id window) {
    for(fw_window *w=windows;w;w=w->next)if(w->window==window)return w;
    return NULL;
}
static signed char should_close(id self,sel_t sel,id window) {
    (void)self;(void)sel;fw_window *w=find_window(window);
    if(w){fw_event_t e={0};e.kind=1;push(w,e);}return 0;
}
static void resized(id self,sel_t sel,id notification) {
    (void)self;(void)sel;fw_window *w=find_window(M0(notification,"object"));
    if(w){fw_event_t e={0};e.kind=2;push(w,e);}
}
static unsigned long app_should_terminate(id self,sel_t sel,id sender) {
    (void)self;(void)sel;(void)sender;
    if(!windows)return 1;
    for(fw_window *w=windows;w;w=w->next){fw_event_t e={0};e.kind=1;push(w,e);}
    fw_wake();
    return 0; /* NSTerminateCancel: let the application close windows cleanly */
}
static unsigned long drag_entered(id self,sel_t sel,id info){(void)self;(void)sel;(void)info;return 1;}
static signed char drag_performed(id self,sel_t sel,id info) {
    (void)self;(void)sel;
    id board=M0(info,"draggingPasteboard");
    id classes=M1(get_class("NSArray"),"arrayWithObject:",get_class("NSURL"));
    id urls=((id(*)(id,sel_t,id,id))message)(board,S("readObjectsForClasses:options:"),classes,NULL);
    unsigned long n=urls?L0(urls,"count"):0;
    for(unsigned long k=0;k<n;k++) {
        id url=((id(*)(id,sel_t,unsigned long))message)(urls,S("objectAtIndex:"),k);
        id path=M0(url,"path");
        const char *s=path?(const char*)M0(path,"UTF8String"):NULL;
        if(s)push_open_file(s);
    }
    if(n)fw_wake();
    return n>0;
}
static signed char app_open_file(id self,sel_t sel,id sender,id filename) {
    (void)self;(void)sel;(void)sender;
    const char *s=filename?(const char*)M0(filename,"UTF8String"):NULL;
    if(s){push_open_file(s);fw_wake();return 1;}
    return 0;
}
static void app_open_files(id self,sel_t sel,id sender,id filenames) {
    (void)self;(void)sel;
    unsigned long n=filenames?L0(filenames,"count"):0;
    for(unsigned long i=0;i<n;++i){
        id item=((id(*)(id,sel_t,unsigned long))message)(filenames,S("objectAtIndex:"),i);
        const char *s=item?(const char*)M0(item,"UTF8String"):NULL;
        if(s)push_open_file(s);
    }
    ((void(*)(id,sel_t,unsigned long))message)(sender,S("replyToOpenOrPrint:"),0);
    fw_wake();
}
static signed char app_terminate_after_last_closed(id self,sel_t sel,id sender) {
    (void)self;(void)sel;(void)sender;
    return 0;
}
static id menu_item(id title,const char *action,const char *key,unsigned long mask,id target) {
    id item=((id(*)(id,sel_t,id,sel_t,id))message)(M0(get_class("NSMenuItem"),"alloc"),
        S("initWithTitle:action:keyEquivalent:"),title,action?S(action):NULL,string(key?key:""));
    if(target)V1(item,"setTarget:",target);
    if(mask)((void(*)(id,sel_t,unsigned long))message)(item,S("setKeyEquivalentModifierMask:"),mask);
    return item;
}
static id menu_target;
/* An item of an application's menu was chosen: its tag goes to the key window. */
static void menu_chosen(id self,sel_t sel,id sender) {
    (void)self;(void)sel;
    long tag=((long(*)(id,sel_t))message)(sender,S("tag"));
    fw_window *w=find_window(M0(app,"keyWindow"));if(!w)w=windows;
    if(w){fw_event_t e={0};e.kind=16;e.button=(int)tag;push(w,e);fw_wake();}
}
static id key_string(const char *k) {
    /* named keys as AppKit's function-key characters, else the UTF-8 text */
    static const struct {const char *name;unsigned short c;} named[]={
        {"up",0xF700},{"down",0xF701},{"left",0xF702},{"right",0xF703},{"delete",0xF728},
        {"backspace",8},{"enter",13},{"escape",27},{"tab",9},{"space",32},{"home",0xF729},
        {"end",0xF72B},{"pageup",0xF72C},{"pagedown",0xF72D},{"insert",0xF727}};
    unsigned short c=0;
    for(size_t i=0;i<sizeof named/sizeof named[0];++i)if(!strcmp(k,named[i].name))c=named[i].c;
    if(!c && (k[0]=='f'||k[0]=='F') && k[1]>='1' && k[1]<='9'){int n=atoi(k+1);if(n>=1&&n<=12)c=(unsigned short)(0xF704+n-1);}
    if(!c)return string(k);
    return ((id(*)(id,sel_t,const unsigned short*,unsigned long))message)(get_class("NSString"),
        S("stringWithCharacters:length:"),&c,1);
}
static void add_app_menu(id bar);
static void add_window_menu(id bar);
static void apply_menu(const char *spec) {
    /* Lines of tab-separated fields: "M title" a menu, "I tag flags key mods label"
       an item (flags 1 disabled, 2 checked; mods 1 shift, 2 control, 4 option,
       8 command), "S" a separator. */
    id pool=M0(get_class("NSAutoreleasePool"),"new");
    id bar=M0(get_class("NSMenu"),"new");
    add_app_menu(bar);
    id menu=NULL;
    const char *at=spec;
    while(at && *at){
        const char *end=strchr(at,'\n');size_t n=end?(size_t)(end-at):strlen(at);
        char *line=malloc(n+1);if(!line)break;memcpy(line,at,n);line[n]=0;
        char *f[6]={0};int nf=0;char *p=line;
        while(nf<6){f[nf++]=p;char *t=strchr(p,'\t');if(!t||nf==6)break;*t=0;p=t+1;}
        if(line[0]=='M' && nf>=2){
            id item=M0(get_class("NSMenuItem"),"new");
            menu=M1(M0(get_class("NSMenu"),"alloc"),"initWithTitle:",string(f[1]));
            B1(menu,"setAutoenablesItems:",0);
            V1(item,"setTitle:",string(f[1]));
            V1(item,"setSubmenu:",menu);
            V1(bar,"addItem:",item);
        } else if(line[0]=='S' && menu){
            V1(menu,"addItem:",M0(get_class("NSMenuItem"),"separatorItem"));
        } else if(line[0]=='I' && menu && nf==6){
            long tag=atol(f[1]);int flags=atoi(f[2]);int mods=atoi(f[4]);
            id item=((id(*)(id,sel_t,id,sel_t,id))message)(M0(get_class("NSMenuItem"),"alloc"),
                S("initWithTitle:action:keyEquivalent:"),string(f[5]),S("fortwinMenu:"),
                f[3][0]?key_string(f[3]):string(""));
            V1(item,"setTarget:",menu_target);
            ((void(*)(id,sel_t,long))message)(item,S("setTag:"),tag);
            unsigned long mask=((mods&1)?(1ul<<17):0)|((mods&2)?(1ul<<18):0)|((mods&4)?(1ul<<19):0)|((mods&8)?(1ul<<20):0);
            if(f[3][0])((void(*)(id,sel_t,unsigned long))message)(item,S("setKeyEquivalentModifierMask:"),mask);
            B1(item,"setEnabled:",(flags&1)?0:1);
            ((void(*)(id,sel_t,long))message)(item,S("setState:"),(flags&2)?1:0);
            V1(menu,"addItem:",item);
        }
        free(line);
        at=end?end+1:NULL;
    }
    add_window_menu(bar);
    V1(app,"setMainMenu:",bar);
    V0(pool,"drain");
}
int fw_menu(void *p,const char *spec) {
    fw_window *w=p;if(!w)return 0;
    free(w->menu_spec);w->menu_spec=strdup(spec?spec:"");
    id key=M0(app,"keyWindow");
    if(key==w->window || (!key && windows==w))apply_menu(w->menu_spec);
    return 1;
}
static void became_key(id self,sel_t sel,id notification) {
    (void)self;(void)sel;fw_window *w=find_window(M0(notification,"object"));
    if(w && w->menu_spec)apply_menu(w->menu_spec);
}
static void add_app_menu(id bar) {
    id pinfo=M0(get_class("NSProcessInfo"),"processInfo");
    id name=pinfo?M0(pinfo,"processName"):string("App");
    /* App menu */
    id app_item=M0(get_class("NSMenuItem"),"new");
    id app_menu=M1(M0(get_class("NSMenu"),"alloc"),"initWithTitle:",name);
    id hide_title=M1(string("Hide "),"stringByAppendingString:",name);
    id quit_title=M1(string("Quit "),"stringByAppendingString:",name);
    V1(app_menu,"addItem:",menu_item(hide_title,"hide:","h",0,app));
    V1(app_menu,"addItem:",menu_item(string("Hide Others"),"hideOtherApplications:","h",(1ul<<20)|(1ul<<19),app));
    V1(app_menu,"addItem:",menu_item(string("Show All"),"unhideAllApplications:","",0,app));
    V1(app_menu,"addItem:",M0(get_class("NSMenuItem"),"separatorItem"));
    V1(app_menu,"addItem:",menu_item(quit_title,"terminate:","q",0,app));
    V1(app_item,"setSubmenu:",app_menu);
    V1(bar,"addItem:",app_item);
}
static void add_window_menu(id bar) {
    id win_item=M0(get_class("NSMenuItem"),"new");
    id win_menu=M1(M0(get_class("NSMenu"),"alloc"),"initWithTitle:",string("Window"));
    V1(win_menu,"addItem:",menu_item(string("Minimize"),"performMiniaturize:","m",0,NULL));
    V1(win_menu,"addItem:",menu_item(string("Zoom"),"performZoom:","",0,NULL));
    V1(win_menu,"addItem:",M0(get_class("NSMenuItem"),"separatorItem"));
    V1(win_menu,"addItem:",menu_item(string("Enter Full Screen"),"toggleFullScreen:","f",(1ul<<20)|(1ul<<18),NULL));
    V1(win_item,"setSubmenu:",win_menu);
    V1(bar,"addItem:",win_item);
    V1(app,"setWindowsMenu:",win_menu);
}
static void setup_macos_menu(void) {
    /* until an application gives its menus: the application, File and Window menus */
    id bar=M0(get_class("NSMenu"),"new");
    add_app_menu(bar);
    id file_item=M0(get_class("NSMenuItem"),"new");
    id file_menu=M1(M0(get_class("NSMenu"),"alloc"),"initWithTitle:",string("File"));
    V1(file_menu,"addItem:",menu_item(string("Close Window"),"performClose:","w",0,NULL));
    V1(file_item,"setSubmenu:",file_menu);
    V1(bar,"addItem:",file_item);
    add_window_menu(bar);
    V1(app,"setMainMenu:",bar);
}
static void pump(id ev) {
    if(!ev)return;
    fw_window *w=find_window(M0(ev,"window"));
    if(!w){V1(app,"sendEvent:",ev);return;}
    unsigned long type=L0(ev,"type"),flags=L0(ev,"modifierFlags");
    fw_event_t e={0};
    e.mods=((flags&(1ul<<17))?1:0)|((flags&(1ul<<18))?2:0)|
           ((flags&(1ul<<19))?4:0)|((flags&(1ul<<20))?8:0);
    point_t pt=((point_t(*)(id,sel_t))message)(ev,S("locationInWindow"));
    rect_t r=bounds(w->view,"bounds");double scale=D0(w->window,"backingScaleFactor");
    int in_view=(pt.x>=0.0 && pt.y>=0.0 && pt.x<=r.size.width && pt.y<=r.size.height);
    e.x=(float)(pt.x*scale);e.y=(float)((r.size.height-pt.y)*scale);
    /* Controls the application placed in the content view (native views)
     * take the pointer over them, and the keys while one of them edits. */
    if(type<=7||type==22||type==25||type==26||type==27) {
        id frame=M0(w->view,"superview");
        id hit=frame?((id(*)(id,sel_t,point_t))message)(frame,S("hitTest:"),pt):NULL;
        if(hit && hit!=w->view && B1R(hit,"isDescendantOf:",w->view)) {
            if((type==1||type==3) && !B0(w->window,"isKeyWindow"))
                V1(w->window,"makeKeyAndOrderFront:",NULL);
            if(w->inside && type==5){w->inside=0;e.kind=11;push(w,e);}
            V1(app,"sendEvent:",ev);return;
        }
    }
    if(type==10||type==11) {
        id responder=M0(w->window,"firstResponder");
        unsigned short code=(unsigned short)L0(ev,"keyCode");
        if(responder && responder!=w->view && responder!=w->window &&
           B1R(responder,"isKindOfClass:",get_class("NSText")) && code!=53 && !(e.mods&8)) {
            V1(app,"sendEvent:",ev);return;
        }
    }
    if(type==1||type==2||type==3||type==4||type==25||type==26) {
        if(pt.y>r.size.height){V1(app,"sendEvent:",ev);return;}
        if(in_view){if(!w->inside){w->inside=1;apply_cursor(w->cursor);}}
        if((type==1||type==3||type==25) && !B0(w->window,"isKeyWindow"))
            V1(w->window,"makeKeyAndOrderFront:",NULL);
        e.kind=(type==1||type==3||type==25)?5:6;
        e.button=(type==1||type==2)?1:((type==3||type==4)?3:2);
    } else if(type==5) {
        if(!in_view) {
            if(w->inside){w->inside=0;apply_cursor(0);e.kind=11;push(w,e);}
            V1(app,"sendEvent:",ev);return;
        }
        if(!w->inside){w->inside=1;apply_cursor(w->cursor);}
        e.kind=4;
    } else if(type==6||type==7||type==27) {
        e.kind=4;
    } else if(type==9) {
        if(w->inside){w->inside=0;apply_cursor(0);e.kind=11;push(w,e);}
        V1(app,"sendEvent:",ev);return;
    }
    else if(type==22){e.kind=7;e.wheel_y=(float)D0(ev,"scrollingDeltaY");e.wheel_x=(float)D0(ev,"scrollingDeltaX");if(B0(ev,"hasPreciseScrollingDeltas")){e.wheel_y/=48.0f;e.wheel_x/=48.0f;}}
    else if(type==30){double m=D0(ev,"magnification");if(m==0.0)return;e.kind=15;e.pinch=(float)exp(m);}
    else if(type==10||type==11) {
        if(type==10 && (e.mods&8)) {
            id menu=M0(app,"mainMenu");
            if(menu && ((signed char(*)(id,sel_t,id))message)(menu,S("performKeyEquivalent:"),ev)) return;
            if((e.mods&~(1|8))==0 && (unsigned short)L0(ev,"keyCode")==50){V1(app,"sendEvent:",ev);return;}
        }
        e.kind=type==10?8:9;e.repeated=(int)B0(ev,"isARepeat");
        id chars=M0(ev,"charactersIgnoringModifiers");
        const char *plain=(const char*)M0(chars,"UTF8String");
        unsigned short k=(unsigned short)L0(ev,"keyCode");
        switch(k){case 36:case 76:e.key=1;break;case 53:e.key=2;break;case 51:e.key=3;break;
        case 48:e.key=4;break;case 49:e.key=5;break;case 117:e.key=6;break;
        case 124:e.key=7;break;case 123:e.key=8;break;case 125:e.key=9;break;case 126:e.key=10;break;
        case 115:e.key=11;break;case 119:e.key=12;break;case 116:e.key=13;break;case 121:e.key=14;break;case 114:e.key=15;break;}
        if(plain && (unsigned char)plain[0]>=32 && (unsigned char)plain[0]<127)e.codepoint=(unsigned char)plain[0];
        push(w,e);
        if(type==10 && !(e.mods&(2|8)) && !e.key) {
            const char *text=(const char*)M0(M0(ev,"characters"),"UTF8String");
            if(text && (unsigned char)text[0]>=32){e.kind=10;strncpy(e.text,text,sizeof e.text-1);push(w,e);}
        } else if(type==10 && e.key==5 && !(e.mods&(2|8))) {
            e.kind=10;strcpy(e.text," ");push(w,e);
        }
        return;
    } else {V1(app,"sendEvent:",ev);return;}
    push(w,e);
}
void *fw_open(const char *title,int width,int height) {
    if(!app){
        if(!dlopen("/System/Library/Frameworks/AppKit.framework/AppKit",RTLD_NOW))return NULL;
        dlopen("/System/Library/Frameworks/QuartzCore.framework/QuartzCore",RTLD_NOW);
        get_class=dlsym(RTLD_DEFAULT,"objc_getClass");selector=dlsym(RTLD_DEFAULT,"sel_registerName");message=dlsym(RTLD_DEFAULT,"objc_msgSend");
        if(!get_class||!selector||!message)return NULL;
        id pool=M0(get_class("NSAutoreleasePool"),"new");
        app=M0(get_class("NSApplication"),"sharedApplication");
        ((void(*)(id,sel_t,long))message)(app,S("setActivationPolicy:"),0);
        mode=M0(string("kCFRunLoopDefaultMode"),"retain");
        id (*allocate)(id,const char*,size_t)=dlsym(RTLD_DEFAULT,"objc_allocateClassPair");
        void (*register_class)(id)=dlsym(RTLD_DEFAULT,"objc_registerClassPair");
        signed char (*add)(id,sel_t,void*,const char*)=dlsym(RTLD_DEFAULT,"class_addMethod");
        delegate_class=allocate(get_class("NSObject"),"FortwinWindowDelegate",0);
        add(delegate_class,S("windowShouldClose:"),(void*)should_close,"c@:@");
        add(delegate_class,S("windowDidResize:"),(void*)resized,"v@:@");
        add(delegate_class,S("windowDidChangeBackingProperties:"),(void*)resized,"v@:@");
        add(delegate_class,S("windowDidBecomeKey:"),(void*)became_key,"v@:@");
        /* files dragged from the Finder: the window passes its drags to us */
        add(delegate_class,S("draggingEntered:"),(void*)drag_entered,"Q@:@");
        add(delegate_class,S("performDragOperation:"),(void*)drag_performed,"c@:@");
        register_class(delegate_class);
        id target_class=allocate(get_class("NSObject"),"FortwinMenuTarget",0);
        add(target_class,S("fortwinMenu:"),(void*)menu_chosen,"v@:@");
        register_class(target_class);
        menu_target=M0(target_class,"new");
        app_delegate_class=allocate(get_class("NSObject"),"FortwinAppDelegate",0);
        add(app_delegate_class,S("applicationShouldTerminate:"),(void*)app_should_terminate,"Q@:@");
        add(app_delegate_class,S("applicationShouldTerminateAfterLastWindowClosed:"),(void*)app_terminate_after_last_closed,"c@:@");
        add(app_delegate_class,S("application:openFile:"),(void*)app_open_file,"c@:@@");
        add(app_delegate_class,S("application:openFiles:"),(void*)app_open_files,"v@:@@");
        register_class(app_delegate_class);
        app_delegate=M0(app_delegate_class,"new");
        V1(app,"setDelegate:",app_delegate);
        setup_macos_menu();
        V0(app,"finishLaunching");
        V0(pool,"drain");
    }
    fw_window *w=calloc(1,sizeof *w);if(!w)return NULL;
    id pool=M0(get_class("NSAutoreleasePool"),"new");
    rect_t screen=bounds(M0(get_class("NSScreen"),"mainScreen"),"visibleFrame");
    rect_t rect={{0,0},{fmin(width,screen.size.width*0.9),fmin(height,screen.size.height*0.9)}};
    w->window=((id(*)(id,sel_t,rect_t,unsigned long,unsigned long,signed char))message)(
        M0(get_class("NSWindow"),"alloc"),S("initWithContentRect:styleMask:backing:defer:"),rect,15,2,0);
    if(!w->window){free(w);V0(pool,"drain");return NULL;}
    B1(w->window,"setReleasedWhenClosed:",0);
    ((void(*)(id,sel_t,unsigned long))message)(w->window,S("setCollectionBehavior:"),1ul<<7);
    w->view=M0(w->window,"contentView");B1(w->view,"setWantsLayer:",1);
    B1(M0(w->view,"layer"),"setOpaque:",1);
    B1(w->window,"setAcceptsMouseMovedEvents:",1);
    V1(w->window,"setTitle:",string(title));
    if(!windows) {
        V0(w->window,"center");
    } else {
        id ref=M0(app,"keyWindow");
        if(!ref || !find_window(ref))ref=windows->window;
        rect_t f=bounds(ref,"frame");
        point_t pt={f.origin.x,f.origin.y+f.size.height};
        ((point_t(*)(id,sel_t,point_t))message)(w->window,S("cascadeTopLeftFromPoint:"),pt);
    }
    w->delegate=M0(delegate_class,"new");V1(w->window,"setDelegate:",w->delegate);
    V1(w->window,"registerForDraggedTypes:",M1(get_class("NSArray"),"arrayWithObject:",string("public.file-url")));
    w->next=windows;windows=w;V0(pool,"drain");return w;
}
static void surfaces_free(fw_window *w);
void fw_close(void *p) {
    fw_window *w=p;fw_window **at=&windows;while(*at && *at!=w)at=&(*at)->next;
    if(*at)*at=w->next;V1(w->window,"setDelegate:",NULL);V0(w->window,"close");
    V0(w->delegate,"release");V0(w->window,"release");surfaces_free(w);free(w->menu_spec);free(w);
}
int fw_event(void *p,fw_event_t *e) {
    fw_window *w=p;
    if(w->head==w->tail || held_event) {
        id pool=M0(get_class("NSAutoreleasePool"),"new");
        if(held_event){pump(held_event);V0(held_event,"release");held_event=NULL;}
        id ev;
        while((ev=((id(*)(id,sel_t,unsigned long,id,id,signed char))message)(app,
            S("nextEventMatchingMask:untilDate:inMode:dequeue:"),~0ul,M0(get_class("NSDate"),"distantPast"),mode,1)))pump(ev);
        V0(app,"updateWindows");V0(pool,"drain");
    }
    if(w->head==w->tail)return 0;*e=w->events[w->head];w->head=(w->head+1)%2048;return 1;
}
void fw_info(void *p,int *width,int *height,float *scale) {
    fw_window *w=p;rect_t r=bounds(w->view,"bounds");*scale=(float)D0(w->window,"backingScaleFactor");
    *width=(int)lround(r.size.width**scale);*height=(int)lround(r.size.height**scale);
}
void fw_wait(void *p,int ms) {
    (void)p;
    if(held_event || open_head!=open_tail)return;
    for(fw_window *x=windows;x;x=x->next)if(x->head!=x->tail)return;
    id pool=M0(get_class("NSAutoreleasePool"),"new");
    id until=ms<0?M0(get_class("NSDate"),"distantFuture"):
        ((id(*)(id,sel_t,double))message)(get_class("NSDate"),S("dateWithTimeIntervalSinceNow:"),ms/1000.0);
    held_event=((id(*)(id,sel_t,unsigned long,id,id,signed char))message)(app,
        S("nextEventMatchingMask:untilDate:inMode:dequeue:"),~0ul,until,mode,1);
    if(held_event)V0(held_event,"retain");V0(pool,"drain");
}
void fw_wake(void) {
    if(!app)return;
    id ev=((id(*)(id,sel_t,unsigned long,point_t,unsigned long,double,long,id,short,long,long))message)(
        get_class("NSEvent"),S("otherEventWithType:location:modifierFlags:timestamp:windowNumber:context:subtype:data1:data2:"),
        15,(point_t){0,0},0,0.0,0,NULL,0,0,0);
    ((void(*)(id,sel_t,id,signed char))message)(app,S("postEvent:atStart:"),ev,0);
}
void fw_title(void *p,const char *s){V1(((fw_window*)p)->window,"setTitle:",string(s));}
void fw_size(void *p,int width,int height){fw_window *w=p;double scale=D0(w->window,"backingScaleFactor");((void(*)(id,sel_t,size_t2))message)(w->window,S("setContentSize:"),(size_t2){width/scale,height/scale});}
void fw_visible(void *p,int visible){fw_window *w=p;if(visible){V1(w->window,"makeKeyAndOrderFront:",NULL);B1(app,"activateIgnoringOtherApps:",1);}else V1(w->window,"orderOut:",NULL);}
void fw_maximize(void *p){V1(((fw_window*)p)->window,"zoom:",NULL);}
/* macOS full screen in its own space; toggleFullScreen: only toggles, so
 * the style mask's full-screen bit (1<<14) says whether it is needed. */
void fw_fullscreen(void *p,int on){
    fw_window *w=p;int is=(L0(w->window,"styleMask")&(1ul<<14))!=0;
    if(is!=(on!=0))V1(w->window,"toggleFullScreen:",NULL);
}
void fw_cursor(void *p,int kind){
    fw_window *w=p;if(!w)return;
    if(kind<0||kind>6)kind=0;
    if(w->cursor==kind)return;
    w->cursor=kind;
    if(w->inside)apply_cursor(kind);
}
/* The picture lies in memory that the window server reads as it is. While it
 * reads one surface the next frame goes into another, which first gets all that
 * changed since it was last written. */
static int (*surface_lock)(void*,uint32_t,uint32_t*),(*surface_unlock)(void*,uint32_t,uint32_t*);
static int (*surface_in_use)(void*);
static unsigned char *(*surface_memory)(void*);
static size_t (*surface_row)(void*);
static void *surface_make(int width,int height) {
    static void *(*create)(id);
    static void (*set_value)(void*,id,void*);
    static void *colours;
    if(!create) {
        void *(*space_named)(id)=dlsym(RTLD_DEFAULT,"CGColorSpaceCreateWithName");
        void *(*space_list)(void*)=dlsym(RTLD_DEFAULT,"CGColorSpaceCopyPropertyList");
        id *srgb=dlsym(RTLD_DEFAULT,"kCGColorSpaceSRGB");
        surface_lock=dlsym(RTLD_DEFAULT,"IOSurfaceLock");surface_unlock=dlsym(RTLD_DEFAULT,"IOSurfaceUnlock");
        surface_in_use=dlsym(RTLD_DEFAULT,"IOSurfaceIsInUse");
        surface_memory=dlsym(RTLD_DEFAULT,"IOSurfaceGetBaseAddress");
        surface_row=dlsym(RTLD_DEFAULT,"IOSurfaceGetBytesPerRow");
        set_value=dlsym(RTLD_DEFAULT,"IOSurfaceSetValue");
        create=dlsym(RTLD_DEFAULT,"IOSurfaceCreate");
        if(space_named && space_list && srgb)colours=space_list(space_named(*srgb));
    }
    if(!create)return NULL;
    static const char *const names[4]={"IOSurfaceWidth","IOSurfaceHeight","IOSurfaceBytesPerElement","IOSurfacePixelFormat"};
    const int values[4]={width,height,4,'BGRA'};
    id list=M0(get_class("NSMutableDictionary"),"dictionary");
    for(int k=0;k<4;++k)
        ((void(*)(id,sel_t,id,id))message)(list,S("setObject:forKey:"),
            ((id(*)(id,sel_t,int))message)(get_class("NSNumber"),S("numberWithInt:"),values[k]),string(names[k]));
    void *surface=create(list);
    if(surface && colours)set_value(surface,string("IOSurfaceColorSpace"),colours);
    return surface;
}
static void surfaces_free(fw_window *w) {
    for(int k=0;k<SURFACES;++k) {
        if(w->surfaces[k].memory)V0(w->surfaces[k].memory,"release");
        free(w->surfaces[k].from);
        memset(&w->surfaces[k],0,sizeof w->surfaces[k]);
    }
}
static void surface_note(fw_surface *s,int strips,const int *a) {
    for(int k=a[1]/STRIP;k<strips && k*STRIP<a[1]+a[3];++k) {
        if(a[0]<s->from[k])s->from[k]=a[0];
        if(a[0]+a[2]>s->to[k])s->to[k]=a[0]+a[2];
    }
}
void fw_present(void *p,const unsigned char *rgba,int width,int height,const int *areas,int count) {
    fw_window *w=p;int strips=(height+STRIP-1)/STRIP;const int all[4]={0,0,width,height};
    id pool=M0(get_class("NSAutoreleasePool"),"new");
    if(width<1 || height<1) {
        surfaces_free(w);w->width=w->height=0;
        V1(M0(w->view,"layer"),"setContents:",NULL);V0(pool,"drain");return;
    }
    if(w->width!=width || w->height!=height){surfaces_free(w);w->width=width;w->height=height;w->shown=-1;}
    for(int k=0;k<SURFACES;++k) {
        if(!w->surfaces[k].memory)continue;
        if(count<0)surface_note(&w->surfaces[k],strips,all);
        for(int n=0;n<count;++n)surface_note(&w->surfaces[k],strips,areas+4*n);
    }
    int next=-1;
    for(int k=0;k<SURFACES && next<0;++k)
        if(k!=w->shown && w->surfaces[k].memory && !surface_in_use(w->surfaces[k].memory))next=k;
    for(int k=0;k<SURFACES && next<0;++k)
        if(!w->surfaces[k].memory) {
            fw_surface *s=&w->surfaces[k];
            s->from=malloc(2*sizeof(int)*(size_t)strips);s->to=s->from+strips;
            if(s->from)s->memory=surface_make(width,height);
            if(!s->memory){free(s->from);s->from=NULL;V0(pool,"drain");return;}
            for(int n=0;n<strips;++n){s->from[n]=0;s->to[n]=width;}
            next=k;
        }
    if(next<0)next=(w->shown+1)%SURFACES;
    fw_surface *s=&w->surfaces[next];
    surface_lock(s->memory,0,NULL);
    for(int n=0;n<strips;++n) {
        if(s->to[n]>s->from[n])
            copy_area(surface_memory(s->memory),surface_row(s->memory),rgba,(size_t)width*4,s->from[n],n*STRIP,
                s->to[n]-s->from[n],(n+1)*STRIP<height?STRIP:height-n*STRIP);
        s->from[n]=width;s->to[n]=0;
    }
    surface_unlock(s->memory,0,NULL);
    id layer=M0(w->view,"layer"),change=get_class("CATransaction");
    V0(change,"begin");B1(change,"setDisableActions:",1);
    V1(layer,"setContents:",s->memory);
    ((void(*)(id,sel_t,double))message)(layer,S("setContentsScale:"),D0(w->window,"backingScaleFactor"));
    V0(change,"commit");V0(change,"flush");
    w->shown=next;
    V0(pool,"drain");
}
void fw_clipboard_set(const char *text){id paste=M0(get_class("NSPasteboard"),"generalPasteboard");V0(paste,"clearContents");((signed char(*)(id,sel_t,id,id))message)(paste,S("setString:forType:"),string(text),string("public.utf8-plain-text"));}
int fw_clipboard_get(char *text,int capacity){id value=M1(M0(get_class("NSPasteboard"),"generalPasteboard"),"stringForType:",string("public.utf8-plain-text"));const char *s=value?(const char*)M0(value,"UTF8String"):NULL;if(!s)return 0;size_t n=strlen(s);if(capacity>(int)n)memcpy(text,s,n+1);return (int)n;}
/* The text and, where given, the same content as HTML (public.html). */
void fw_clipboard_set_html(const char *text,const char *html){
    id paste=M0(get_class("NSPasteboard"),"generalPasteboard");V0(paste,"clearContents");
    ((signed char(*)(id,sel_t,id,id))message)(paste,S("setString:forType:"),string(text),string("public.utf8-plain-text"));
    if(html && *html)((signed char(*)(id,sel_t,id,id))message)(paste,S("setString:forType:"),string(html),string("public.html"));
}
int fw_clipboard_get_html(char *text,int capacity){
    id value=M1(M0(get_class("NSPasteboard"),"generalPasteboard"),"stringForType:",string("public.html"));
    const char *s=value?(const char*)M0(value,"UTF8String"):NULL;if(!s)return 0;
    size_t n=strlen(s);if(capacity>(int)n)memcpy(text,s,n+1);return (int)n;
}
int fw_mods(void){unsigned long flags=L0(get_class("NSEvent"),"modifierFlags");return ((flags&(1ul<<17))?1:0)|((flags&(1ul<<18))?2:0)|((flags&(1ul<<19))?4:0)|((flags&(1ul<<20))?8:0);}
double fw_time(void){struct timespec t;clock_gettime(CLOCK_MONOTONIC,&t);return t.tv_sec+t.tv_nsec/1e9;}
#endif

#ifdef _WIN32
int fw_menu(void *p, const char *spec) {(void)p;(void)spec;return 0;}
void fw_clipboard_set_html(const char *text, const char *html) {(void)html; fw_clipboard_set(text);}
int fw_clipboard_get_html(char *text, int capacity) {(void)text;(void)capacity;return 0;}
int fw_pop_open_file(char *out, int capacity) {
    if(dropped_head==dropped_tail)return 0;
    char *s=dropped[dropped_head];dropped[dropped_head]=NULL;dropped_head=(dropped_head+1)%64;
    size_t n=strlen(s);
    if(capacity>(int)n)memcpy(out,s,n+1);
    else if(capacity>0){memcpy(out,s,(size_t)capacity-1);out[capacity-1]=0;}
    free(s);
    return (int)n;
}
#endif
#if defined(_WIN32) || defined(__APPLE__)
void fw_send_key(void *p, int codepoint, int state) {
    fw_window *w=p;
    fw_event_t e={0};e.kind=8;e.codepoint=codepoint;
    e.mods=(state&1)|((state&4)?2:0)|((state&8)?4:0)|((state&64)?8:0);
    push(w,e);e.kind=9;push(w,e);
    fw_wake();
}
#endif
