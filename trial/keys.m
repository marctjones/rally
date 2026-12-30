// From a typed letter to its pixels on a Mac's screen (rally #690). keyscreen PID KEYS OUT.csv
// Clicks into the middle of the program's front window, types letters 120 to 170 ms apart at the system's input, and watches the
// line it types in with ScreenCaptureKit. Every time is in seconds of CACurrentMediaTime, as NSEvent's and Metal's are.
// clang -O2 -fobjc-arc -framework Cocoa -framework ScreenCaptureKit -framework CoreMedia -framework CoreVideo -framework QuartzCore keyscreen.m -o keyscreen
#import <Cocoa/Cocoa.h>
#import <QuartzCore/QuartzCore.h>
#import <ScreenCaptureKit/ScreenCaptureKit.h>
#import <mach/mach_time.h>
static double seconds(uint64_t t) { static mach_timebase_info_data_t b; if (!b.denom) mach_timebase_info(&b); return (double)t * b.numer / b.denom / 1e9; }
static void fail(NSString *s) { fprintf(stderr, "keyscreen: %s\n", s.UTF8String); exit(2); }
@interface Watch : NSObject <SCStreamOutput, SCStreamDelegate> { @public NSLock *lock; uint64_t last; double shown, got; int changes, frames; } @end
@implementation Watch
- (void)stream:(SCStream *)s didOutputSampleBuffer:(CMSampleBufferRef)b ofType:(SCStreamOutputType)type {
  double now = CACurrentMediaTime();
  NSArray *all = (__bridge NSArray *)CMSampleBufferGetSampleAttachmentsArray(b, false);
  NSDictionary *d = all.firstObject;
  if (!d || [d[SCStreamFrameInfoStatus] intValue] != SCFrameStatusComplete) return;
  CVImageBufferRef p = CMSampleBufferGetImageBuffer(b); if (!p) return;
  CVPixelBufferLockBaseAddress(p, kCVPixelBufferLock_ReadOnly);
  size_t w = CVPixelBufferGetWidth(p), h = CVPixelBufferGetHeight(p), stride = CVPixelBufferGetBytesPerRow(p);
  const uint8_t *px = CVPixelBufferGetBaseAddress(p); uint64_t x = 1469598103934665603ULL;
  for (size_t y = 0; y < h; y++) { const uint32_t *row = (const uint32_t *)(px + y * stride); for (size_t i = 0; i < w; i++) x = (x ^ row[i]) * 1099511628211ULL; }
  CVPixelBufferUnlockBaseAddress(p, kCVPixelBufferLock_ReadOnly);
  [lock lock]; frames++;
  if (x != last) { last = x; changes++; shown = seconds([d[SCStreamFrameInfoDisplayTime] unsignedLongLongValue]); got = now; }
  [lock unlock];
}
- (void)stream:(SCStream *)s didStopWithError:(NSError *)e { fail([@"the stream stopped: " stringByAppendingString:e.localizedDescription]); }
@end
static CGRect window_of(pid_t pid) {
  NSArray *l = CFBridgingRelease(CGWindowListCopyWindowInfo(kCGWindowListOptionOnScreenOnly | kCGWindowListExcludeDesktopElements, kCGNullWindowID));
  for (NSDictionary *d in l) if ([d[(id)kCGWindowOwnerPID] intValue] == pid && [d[(id)kCGWindowLayer] intValue] == 0) {
    CGRect r; CGRectMakeWithDictionaryRepresentation((CFDictionaryRef)d[(id)kCGWindowBounds], &r);
    if (r.size.width > 300 && r.size.height > 200) return r; }
  return CGRectNull;
}
static void key(CGKeyCode c) { for (int down = 1; down >= 0; down--) { CGEventRef e = CGEventCreateKeyboardEvent(NULL, c, down); CGEventSetFlags(e, 0); CGEventPost(kCGHIDEventTap, e); CFRelease(e); } }
int main(int n, char **a) { @autoreleasepool {
  if (n < 4) fail(@"PID KEYS GOFILE");
  pid_t pid = atoi(a[1]); int keys = atoi(a[2]); NSString *go = [NSString stringWithUTF8String:a[3]]; setvbuf(stdout, NULL, _IOLBF, 0);
  fprintf(stderr, "may post events: %d, may see the screen: %d\n", CGPreflightPostEventAccess(), CGPreflightScreenCaptureAccess());
  CGRect r = CGRectNull;
  for (int i = 0; i < 600 && CGRectIsNull(r); i++) { usleep(100000); r = window_of(pid); }
  if (CGRectIsNull(r)) fail(@"no window");
  sleep(4); r = window_of(pid);
  [[NSRunningApplication runningApplicationWithProcessIdentifier:pid] activateWithOptions:0];
  CGPoint at = CGPointMake(CGRectGetMidX(r), CGRectGetMidY(r));
  for (int t = 0; t < 2; t++) { CGEventRef e = CGEventCreateMouseEvent(NULL, t ? kCGEventLeftMouseUp : kCGEventLeftMouseDown, at, kCGMouseButtonLeft); CGEventPost(kCGHIDEventTap, e); CFRelease(e); usleep(50000); }
  sleep(1);
  fprintf(stderr, "window %.0f,%.0f %.0fx%.0f, front %s\n", r.origin.x, r.origin.y, r.size.width, r.size.height, NSWorkspace.sharedWorkspace.frontmostApplication.localizedName.UTF8String);
  __block SCShareableContent *content = nil; dispatch_semaphore_t done = dispatch_semaphore_create(0);
  [SCShareableContent getShareableContentWithCompletionHandler:^(SCShareableContent *c, NSError *e) { if (e) fprintf(stderr, "content: %s\n", e.localizedDescription.UTF8String); content = c; dispatch_semaphore_signal(done); }];
  if (dispatch_semaphore_wait(done, dispatch_time(DISPATCH_TIME_NOW, 20 * NSEC_PER_SEC)) || !content.displays.count) fail(@"the screen cannot be seen");
  SCDisplay *display = content.displays.firstObject;
  SCContentFilter *filter = [[SCContentFilter alloc] initWithDisplay:display excludingWindows:@[]];
  SCStreamConfiguration *c = [SCStreamConfiguration new];
  double scale = CGDisplayModeGetPixelWidth(CGDisplayCopyDisplayMode(display.displayID)) / (double)CGDisplayModeGetWidth(CGDisplayCopyDisplayMode(display.displayID));
  // three lines or so round the one typed in
  CGRect strip = CGRectMake(r.origin.x + 4, r.origin.y + 40, r.size.width - 40, 260);
  c.sourceRect = strip; c.width = strip.size.width * scale; c.height = strip.size.height * scale;
  c.minimumFrameInterval = CMTimeMake(1, 240); c.queueDepth = 8; c.showsCursor = NO; c.pixelFormat = kCVPixelFormatType_32BGRA;
  Watch *w = [Watch new]; w->lock = [NSLock new];
  SCStream *stream = [[SCStream alloc] initWithFilter:filter configuration:c delegate:w];
  NSError *e = nil;
  if (![stream addStreamOutput:w type:SCStreamOutputTypeScreen sampleHandlerQueue:dispatch_queue_create("watch", dispatch_queue_attr_make_with_qos_class(NULL, QOS_CLASS_USER_INTERACTIVE, 0)) error:&e]) fail(e.localizedDescription);
  [stream startCaptureWithCompletionHandler:^(NSError *e) { if (e) fail(e.localizedDescription); dispatch_semaphore_signal(done); }];
  dispatch_semaphore_wait(done, dispatch_time(DISPATCH_TIME_NOW, 20 * NSEC_PER_SEC));
  fprintf(stderr, "scale %.0f, refresh %.1f\n", scale, CGDisplayModeGetRefreshRate(CGDisplayCopyDisplayMode(display.displayID)));
  sleep(1);
  CGKeyCode codes[] = {14, 17, 0, 31, 34, 45};  // etaoin
  int lost = 0;
  printf("ready\n");
  while (![NSFileManager.defaultManager fileExistsAtPath:go]) usleep(5000);
  double opened = CACurrentMediaTime();
  for (int i = 0; i < keys; i++) {
    [w->lock lock]; int before = w->changes; [w->lock unlock];
    double t0 = CACurrentMediaTime(), shown = 0;
    key(codes[i % 6]);
    while (CACurrentMediaTime() - t0 < 3) { [w->lock lock]; int now = w->changes; shown = w->shown; [w->lock unlock]; if (now != before) break; shown = 0; usleep(200); }
    if (shown == 0) { lost++; printf("LOST at %.2f s\n", t0 - opened); continue; }
    printf("%s%.2f s: %.0f ms\n", 1e3 * (shown - t0) > 90 ? "SLOW " : "", t0 - opened, 1e3 * (shown - t0));
    usleep(90000);
  }
  printf("over, %d not seen\n", lost);
} return 0; }
