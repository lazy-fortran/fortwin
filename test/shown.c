/* What a native window shows at a pixel as 0xRRGGBB, read from the system; -1 without a picture. */
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
int test_shown(void *window, int x, int y) {
    HDC dc = GetDC(window);
    COLORREF c = GetPixel(dc, x, y);
    ReleaseDC(window, dc);
    return c == CLR_INVALID ? -1 : GetRValue(c) << 16 | GetGValue(c) << 8 | GetBValue(c);
}
#elif defined(__APPLE__)
#include <dlfcn.h>
#include <stddef.h>
int test_shown(void *window, int x, int y) {
    void *(*sel)(const char *) = dlsym(RTLD_DEFAULT, "sel_registerName");
    void *(*send)(void *, void *) = dlsym(RTLD_DEFAULT, "objc_msgSend");
    unsigned char *(*memory)(void *) = dlsym(RTLD_DEFAULT, "IOSurfaceGetBaseAddress");
    size_t (*row)(void *) = dlsym(RTLD_DEFAULT, "IOSurfaceGetBytesPerRow");
    void *s = send(send(send(window, sel("contentView")), sel("layer")), sel("contents"));
    if (!s) return -1;
    const unsigned char *p = memory(s) + y * row(s) + 4 * (size_t)x; /* B G R A */
    return p[3] == 255 ? p[2] << 16 | p[1] << 8 | p[0] : -1;
}
#else
int test_shown(void *window, int x, int y) { (void)window; (void)x; (void)y; return -1; }
#endif
