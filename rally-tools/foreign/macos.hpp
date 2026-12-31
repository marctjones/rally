#include "check.hpp"
#import <Cocoa/Cocoa.h>
#import <Carbon/Carbon.h>
#import <IOSurface/IOSurface.h>
#import <Metal/Metal.h>
#import <QuartzCore/QuartzCore.h>
#import <Security/Security.h>
#import <UserNotifications/UserNotifications.h>
#import <CoreServices/CoreServices.h>
#include <cstdlib>
#include <fcntl.h>
#include <libproc.h>
#include <sqlite3.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <unistd.h>
extern "C" { void *objc_autoreleasePoolPush(void); void objc_autoreleasePoolPop(void *); }   // the runtime gives them out, its headers don't
namespace rally { struct block_literal { void *isa; int flags; int reserved; void (*invoke)(void *, ...); void *descriptor; }; }   // clang's "Block Implementation Specification"
