#import <Foundation/Foundation.h>
#import <Metal/Metal.h>
#import <CoreGraphics/CoreGraphics.h>
#import <ImageIO/ImageIO.h>
#include <dlfcn.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* OpenImageDenoise 2.x C API dynamically resolved at runtime. */
typedef struct OIDNDeviceImpl *OIDNDevice;
typedef struct OIDNBufferImpl *OIDNBuffer;
typedef struct OIDNFilterImpl *OIDNFilter;
enum { MLF_OIDN_FORMAT_FLOAT3 = 3 };

typedef OIDNDevice (*oidnNewMetalDevice_fn)(const id<MTLCommandQueue> *queues, int numQueues);
typedef void (*oidnCommitDevice_fn)(OIDNDevice device);
typedef void (*oidnReleaseDevice_fn)(OIDNDevice device);
typedef int (*oidnGetDeviceError_fn)(OIDNDevice device, const char **outMessage);
typedef OIDNBuffer (*oidnNewSharedBufferFromMetal_fn)(OIDNDevice device, id<MTLBuffer> buffer);
typedef void (*oidnReleaseBuffer_fn)(OIDNBuffer buffer);
typedef OIDNFilter (*oidnNewFilter_fn)(OIDNDevice device, const char *type);
typedef void (*oidnSetFilterImage_fn)(
    OIDNFilter filter, const char *name, OIDNBuffer buffer, int format,
    size_t width, size_t height, size_t byteOffset,
    size_t pixelByteStride, size_t rowByteStride);
typedef void (*oidnSetFilterBool_fn)(OIDNFilter filter, const char *name, bool value);
typedef void (*oidnSetFilterInt_fn)(OIDNFilter filter, const char *name, int value);
typedef void (*oidnCommitFilter_fn)(OIDNFilter filter);
typedef void (*oidnExecuteFilter_fn)(OIDNFilter filter);
typedef void (*oidnReleaseFilter_fn)(OIDNFilter filter);

typedef struct {
  int attempted;
  int loaded;
  oidnNewMetalDevice_fn newMetalDevice;
  oidnCommitDevice_fn commitDevice;
  oidnReleaseDevice_fn releaseDevice;
  oidnGetDeviceError_fn getDeviceError;
  oidnNewSharedBufferFromMetal_fn newSharedBuffer;
  oidnReleaseBuffer_fn releaseBuffer;
  oidnNewFilter_fn newFilter;
  oidnSetFilterImage_fn setFilterImage;
  oidnSetFilterBool_fn setFilterBool;
  oidnSetFilterInt_fn setFilterInt;
  oidnCommitFilter_fn commitFilter;
  oidnExecuteFilter_fn executeFilter;
  oidnReleaseFilter_fn releaseFilter;
} OidnApi;

static OidnApi g_oidn = {0};

static int ensure_oidn_loaded(void) {
  if (g_oidn.attempted) return g_oidn.loaded;
  g_oidn.attempted = 1;

  const char *dirs[5];
  int ndirs = 0;
  const char *envDir = getenv("MLF_OIDN_LIB_DIR");
  if (envDir && *envDir) dirs[ndirs++] = envDir;
  dirs[ndirs++] = "/Applications/Blender.app/Contents/Resources/lib";
  dirs[ndirs++] = "/opt/homebrew/lib";
  dirs[ndirs++] = "/usr/local/lib";

  void *hMain = NULL;
  for (int i = 0; i < ndirs && !hMain; ++i) {
    char pCore[1024], pMetal[1024], pMain[1024];
    snprintf(pCore, sizeof(pCore), "%s/libOpenImageDenoise_core.dylib", dirs[i]);
    snprintf(pMetal, sizeof(pMetal), "%s/libOpenImageDenoise_device_metal.dylib", dirs[i]);
    snprintf(pMain, sizeof(pMain), "%s/libOpenImageDenoise.dylib", dirs[i]);
    (void)dlopen(pCore, RTLD_NOW | RTLD_GLOBAL);
    (void)dlopen(pMetal, RTLD_NOW | RTLD_GLOBAL);
    hMain = dlopen(pMain, RTLD_NOW | RTLD_GLOBAL);
  }
  if (!hMain) {
    hMain = dlopen("libOpenImageDenoise.dylib", RTLD_NOW | RTLD_GLOBAL);
  }
  if (!hMain) return 0;

  g_oidn.newMetalDevice  = (oidnNewMetalDevice_fn)dlsym(hMain, "oidnNewMetalDevice");
  g_oidn.commitDevice    = (oidnCommitDevice_fn)dlsym(hMain, "oidnCommitDevice");
  g_oidn.releaseDevice   = (oidnReleaseDevice_fn)dlsym(hMain, "oidnReleaseDevice");
  g_oidn.getDeviceError  = (oidnGetDeviceError_fn)dlsym(hMain, "oidnGetDeviceError");
  g_oidn.newSharedBuffer = (oidnNewSharedBufferFromMetal_fn)dlsym(hMain, "oidnNewSharedBufferFromMetal");
  g_oidn.releaseBuffer   = (oidnReleaseBuffer_fn)dlsym(hMain, "oidnReleaseBuffer");
  g_oidn.newFilter       = (oidnNewFilter_fn)dlsym(hMain, "oidnNewFilter");
  g_oidn.setFilterImage  = (oidnSetFilterImage_fn)dlsym(hMain, "oidnSetFilterImage");
  g_oidn.setFilterBool   = (oidnSetFilterBool_fn)dlsym(hMain, "oidnSetFilterBool");
  g_oidn.setFilterInt    = (oidnSetFilterInt_fn)dlsym(hMain, "oidnSetFilterInt");
  g_oidn.commitFilter    = (oidnCommitFilter_fn)dlsym(hMain, "oidnCommitFilter");
  g_oidn.executeFilter   = (oidnExecuteFilter_fn)dlsym(hMain, "oidnExecuteFilter");
  g_oidn.releaseFilter   = (oidnReleaseFilter_fn)dlsym(hMain, "oidnReleaseFilter");

  if (!g_oidn.newMetalDevice || !g_oidn.commitDevice || !g_oidn.releaseDevice ||
      !g_oidn.getDeviceError || !g_oidn.newSharedBuffer || !g_oidn.releaseBuffer ||
      !g_oidn.newFilter || !g_oidn.setFilterImage || !g_oidn.setFilterBool ||
      !g_oidn.commitFilter || !g_oidn.executeFilter || !g_oidn.releaseFilter) {
    return 0;
  }
  g_oidn.loaded = 1;
  return 1;
}

#define MAX_RAW_DEVICES 16
#define MAX_BUFFERS     1024
#define MAX_TEXTURES    128
#define MAX_BLAS        32
#define MAX_PSOS        128
#define MAX_LIBS        24

#define MLF_GRAPH_MAGIC 0x5047464Du /* 'MFGP' */
#define OP_BUILD_STATIC_BLAS 1u
#define OP_BUILD_MOTION_BLAS 2u
#define OP_COMPUTE           3u
#define OP_OIDN_DENOISE      4u
#define OP_WRITE_PNG         5u
#define OP_STREAM_FILE       6u

typedef struct {
  id<MTLAccelerationStructure> as;
  id<MTLBuffer> scratch;
  NSUInteger asCap;
  NSUInteger scratchCap;
} ReusableBlas;

typedef struct {
  uint64_t hash;
  size_t len;
  id<MTLLibrary> lib;
} CachedLib;

typedef struct {
  uint64_t srcHash;
  char entry[96];
  id<MTLComputePipelineState> pso;
} PsoSlot;

typedef struct {
  int active;
  int64_t flags;
  id<MTLDevice> dev;
  id<MTLCommandQueue> queue;
  id<MTLBuffer> buffers[MAX_BUFFERS];
  int bufferPrivate[MAX_BUFFERS];
  id<MTLTexture> textures[MAX_TEXTURES];
  ReusableBlas blas[MAX_BLAS];
  id<MTLBuffer> dummyZeroTriBuf;
  CachedLib libs[MAX_LIBS];
  int numLibs;
  PsoSlot psos[MAX_PSOS];

  /* Persistent OIDN state */
  OIDNDevice oidnDev;
  OIDNFilter oidnFilter;
  OIDNBuffer oidnColor, oidnAlbedo, oidnNormal, oidnOut;
  uint32_t oidnW, oidnH;
  uint32_t oidnColSlot, oidnAlbSlot, oidnNrmSlot, oidnOutSlot;
  const void *oidnColPtr, *oidnAlbPtr, *oidnNrmPtr, *oidnOutPtr;

  /* Persistent output stream */
  FILE *streamFp;
  char streamPath[1024];
} GpuContext;

static GpuContext *g_ctxs[MAX_RAW_DEVICES] = {0};
static char g_err_buf[512];

static const char *set_err(const char *fmt, const char *detail) {
  snprintf(g_err_buf, sizeof(g_err_buf), fmt, detail ? detail : "");
  return g_err_buf;
}

static uint64_t fnv1a_64(const void *data, size_t len) {
  const unsigned char *p = (const unsigned char *)data;
  uint64_t h = 14695981039346656037ULL;
  for (size_t i = 0; i < len; ++i) {
    h ^= (uint64_t)p[i];
    h *= 1099511628211ULL;
  }
  return h;
}

static void release_oidn_filter(GpuContext *ctx) {
  if (!ctx || !g_oidn.loaded) return;
  if (ctx->oidnFilter) { g_oidn.releaseFilter(ctx->oidnFilter); ctx->oidnFilter = NULL; }
  if (ctx->oidnColor)  { g_oidn.releaseBuffer(ctx->oidnColor);  ctx->oidnColor = NULL; }
  if (ctx->oidnAlbedo) { g_oidn.releaseBuffer(ctx->oidnAlbedo); ctx->oidnAlbedo = NULL; }
  if (ctx->oidnNormal) { g_oidn.releaseBuffer(ctx->oidnNormal); ctx->oidnNormal = NULL; }
  if (ctx->oidnOut)    { g_oidn.releaseBuffer(ctx->oidnOut);    ctx->oidnOut = NULL; }
  ctx->oidnW = ctx->oidnH = 0;
}

static void destroy_context(GpuContext *ctx) {
  if (!ctx) return;
  if (ctx->streamFp) {
    fflush(ctx->streamFp);
    fclose(ctx->streamFp);
    ctx->streamFp = NULL;
  }
  release_oidn_filter(ctx);
  if (ctx->oidnDev && g_oidn.loaded) {
    g_oidn.releaseDevice(ctx->oidnDev);
    ctx->oidnDev = NULL;
  }
  ctx->active = 0;
}

static GpuContext *get_ctx(int64_t raw_id) {
  if (raw_id < 1 || raw_id > MAX_RAW_DEVICES) return NULL;
  GpuContext *c = g_ctxs[raw_id - 1];
  return (c && c->active) ? c : NULL;
}

static void ensure_blas_storage(id<MTLDevice> dev, ReusableBlas *rb, MTLPrimitiveAccelerationStructureDescriptor *desc) {
  MTLAccelerationStructureSizes sz = [dev accelerationStructureSizesWithDescriptor:desc];
  if (!rb->as || sz.accelerationStructureSize > rb->asCap) {
    NSUInteger allocAs = (NSUInteger)(sz.accelerationStructureSize * 1.15) + 4096;
    rb->as = [dev newAccelerationStructureWithSize:allocAs];
    rb->asCap = allocAs;
  }
  NSUInteger needScratch = sz.buildScratchBufferSize > 256 ? sz.buildScratchBufferSize : 256;
  if (!rb->scratch || needScratch > rb->scratchCap) {
    NSUInteger allocSc = (NSUInteger)(needScratch * 1.15) + 4096;
    rb->scratch = [dev newBufferWithLength:allocSc options:MTLResourceStorageModePrivate];
    rb->scratchCap = allocSc;
  }
}

__attribute__((visibility("default")))
const char *mlf_darwin_gpu_device_new(int64_t flags, int64_t *out_raw_id) {
  @autoreleasepool {
    *out_raw_id = 0;
    int slot = -1;
    for (int i = 0; i < MAX_RAW_DEVICES; ++i) {
      if (!g_ctxs[i] || !g_ctxs[i]->active) { slot = i; break; }
    }
    if (slot < 0) return "darwin GPU context table full";

    id<MTLDevice> dev = MTLCreateSystemDefaultDevice();
    if (!dev) return "Metal device unavailable on this host";
    if ((flags & 2) && ![dev supportsRaytracing]) {
      return "Metal device does not support hardware raytracing";
    }
    id<MTLCommandQueue> queue = [dev newCommandQueue];
    if (!queue) return "failed to create Metal command queue";

    GpuContext *ctx = (GpuContext *)calloc(1, sizeof(GpuContext));
    if (!ctx) return "out of memory allocating GpuContext";
    ctx->active = 1;
    ctx->flags = flags;
    ctx->dev = dev;
    ctx->queue = queue;
    ctx->dummyZeroTriBuf = [dev newBufferWithLength:64 options:MTLResourceStorageModeShared];
    memset([ctx->dummyZeroTriBuf contents], 0, 64);

    if (flags & 1) {
      if (!ensure_oidn_loaded()) {
        destroy_context(ctx);
        free(ctx);
        return "OpenImageDenoise Metal library (libOpenImageDenoise.dylib) unavailable";
      }
      id<MTLCommandQueue> qArr[1] = { queue };
      ctx->oidnDev = g_oidn.newMetalDevice(qArr, 1);
      g_oidn.commitDevice(ctx->oidnDev);
      const char *oerr = NULL;
      if (!ctx->oidnDev || g_oidn.getDeviceError(ctx->oidnDev, &oerr) != 0) {
        const char *msg = set_err("OIDN Metal init failed: %s", oerr ? oerr : "unknown");
        destroy_context(ctx);
        free(ctx);
        return msg;
      }
    }

    if (g_ctxs[slot]) {
      destroy_context(g_ctxs[slot]);
      free(g_ctxs[slot]);
    }
    g_ctxs[slot] = ctx;
    *out_raw_id = (int64_t)(slot + 1);
    return "";
  }
}

__attribute__((visibility("default")))
const char *mlf_darwin_gpu_buffer(
    int64_t raw_dev, int64_t slot_and_flags,
    unsigned char *bytes, size_t array_len,
    int64_t offset, int64_t byte_len, int64_t *out_slot) {
  @autoreleasepool {
    *out_slot = 0;
    GpuContext *ctx = get_ctx(raw_dev);
    if (!ctx) return "invalid GPU context";

    int slot = (int)(slot_and_flags & 0xFFFF);
    int mode = (int)((slot_and_flags >> 16) & 0xFF);
    if (byte_len <= 0 || (uint64_t)byte_len > (1ULL << 31)) {
      return "invalid GPU buffer byte length";
    }

    if (mode == 3) {
      /* Readback from Shared MTLBuffer into caller's mutable ByteArray */
      if (slot <= 0 || slot >= MAX_BUFFERS || !ctx->buffers[slot]) {
        return "GPU readback buffer slot is unbound";
      }
      if (ctx->bufferPrivate[slot]) {
        return "cannot read back from Private-storage GPU buffer";
      }
      if (!bytes || offset < 0 || (uint64_t)offset > array_len ||
          (uint64_t)byte_len > array_len - (uint64_t)offset) {
        return "GPU readback destination slice out of bounds";
      }
      if ((NSUInteger)byte_len > [ctx->buffers[slot] length]) {
        return "GPU readback length exceeds MTLBuffer size";
      }
      memcpy(bytes + offset, [ctx->buffers[slot] contents], (size_t)byte_len);
      *out_slot = slot;
      return "";
    }

    if (slot == 0) {
      for (int i = 1; i < MAX_BUFFERS; ++i) {
        if (!ctx->buffers[i]) { slot = i; break; }
      }
    }
    if (slot <= 0 || slot >= MAX_BUFFERS) return "GPU buffer slot out of range (1..1023)";

    if (mode == 0) {
      if (!bytes || offset < 0 || (uint64_t)offset > array_len ||
          (uint64_t)byte_len > array_len - (uint64_t)offset) {
        return "GPU buffer upload source slice out of bounds";
      }
    }

    int wantPrivate = (mode == 2) ? 1 : 0;
    id<MTLBuffer> buf = ctx->buffers[slot];
    if (!buf || [buf length] < (NSUInteger)byte_len || ctx->bufferPrivate[slot] != wantPrivate) {
      MTLResourceOptions opts = wantPrivate ? MTLResourceStorageModePrivate : MTLResourceStorageModeShared;
      buf = [ctx->dev newBufferWithLength:(NSUInteger)byte_len options:opts];
      if (!buf) return "Metal buffer allocation failed";
      ctx->buffers[slot] = buf;
      ctx->bufferPrivate[slot] = wantPrivate;
    }

    if (mode == 0) {
      memcpy([buf contents], bytes + offset, (size_t)byte_len);
    } else if (mode == 1) {
      memset([buf contents], 0, (size_t)byte_len);
    }

    *out_slot = slot;
    return "";
  }
}

__attribute__((visibility("default")))
const char *mlf_darwin_gpu_texture(
    int64_t raw_dev, int64_t slot,
    int64_t width, int64_t height, int64_t depth, int64_t pixel_format,
    const unsigned char *bytes, size_t array_len, int64_t offset,
    int64_t *out_slot) {
  @autoreleasepool {
    *out_slot = 0;
    GpuContext *ctx = get_ctx(raw_dev);
    if (!ctx) return "invalid GPU context";
    if (width <= 0 || height <= 0 || depth <= 0 || width > 16384 || height > 16384 || depth > 1024) {
      return "invalid GPU texture dimensions";
    }
    MTLPixelFormat fmt;
    size_t bpp = 0;
    if (pixel_format == 0) { fmt = MTLPixelFormatRGBA8Unorm; bpp = 4; }
    else if (pixel_format == 1) { fmt = MTLPixelFormatRGBA16Float; bpp = 8; }
    else if (pixel_format == 2) { fmt = MTLPixelFormatRGBA32Float; bpp = 16; }
    else return "unsupported GPU texture pixel format (expected 0=RGBA8, 1=RGBA16F, 2=RGBA32F)";

    size_t rowBytes = (size_t)width * bpp;
    size_t imgBytes = rowBytes * (size_t)height;
    size_t totalBytes = imgBytes * (size_t)depth;
    if (!bytes || offset < 0 || (uint64_t)offset > array_len || totalBytes > array_len - (uint64_t)offset) {
      return "GPU texture upload slice out of bounds";
    }

    int s = (int)slot;
    if (s == 0) {
      for (int i = 1; i < MAX_TEXTURES; ++i) {
        if (!ctx->textures[i]) { s = i; break; }
      }
    }
    if (s <= 0 || s >= MAX_TEXTURES) return "GPU texture slot out of range (1..127)";

    MTLTextureDescriptor *desc = [[MTLTextureDescriptor alloc] init];
    desc.textureType = (depth > 1) ? MTLTextureType3D : MTLTextureType2D;
    desc.pixelFormat = fmt;
    desc.width = (NSUInteger)width;
    desc.height = (NSUInteger)height;
    desc.depth = (NSUInteger)depth;
    desc.mipmapLevelCount = 1;
    desc.usage = MTLTextureUsageShaderRead;
    desc.storageMode = MTLStorageModeShared;

    id<MTLTexture> tex = [ctx->dev newTextureWithDescriptor:desc];
    if (!tex) return "Metal texture creation failed";

    if (depth > 1) {
      [tex replaceRegion:MTLRegionMake3D(0, 0, 0, (NSUInteger)width, (NSUInteger)height, (NSUInteger)depth)
             mipmapLevel:0
                   slice:0
               withBytes:bytes + offset
             bytesPerRow:rowBytes
           bytesPerImage:imgBytes];
    } else {
      [tex replaceRegion:MTLRegionMake2D(0, 0, (NSUInteger)width, (NSUInteger)height)
             mipmapLevel:0
               withBytes:bytes + offset
             bytesPerRow:rowBytes];
    }
    ctx->textures[s] = tex;
    *out_slot = s;
    return "";
  }
}

__attribute__((visibility("default")))
const char *mlf_darwin_gpu_pipeline(
    int64_t raw_dev,
    const char *msl_src, size_t msl_len,
    const char *entry_name, size_t entry_len,
    int64_t *out_slot) {
  @autoreleasepool {
    *out_slot = 0;
    GpuContext *ctx = get_ctx(raw_dev);
    if (!ctx) return "invalid GPU context";
    if (!msl_src || msl_len == 0 || !entry_name || entry_len == 0 || entry_len >= 95) {
      return "invalid MSL source or kernel entry name";
    }

    uint64_t h = fnv1a_64(msl_src, msl_len);
    for (int i = 1; i < MAX_PSOS; ++i) {
      if (ctx->psos[i].pso && ctx->psos[i].srcHash == h &&
          strlen(ctx->psos[i].entry) == entry_len &&
          memcmp(ctx->psos[i].entry, entry_name, entry_len) == 0) {
        *out_slot = i;
        return "";
      }
    }

    int psoIdx = -1;
    for (int i = 1; i < MAX_PSOS; ++i) {
      if (!ctx->psos[i].pso) { psoIdx = i; break; }
    }
    if (psoIdx < 0) return "GPU pipeline slot table full";

    id<MTLLibrary> lib = nil;
    for (int i = 0; i < ctx->numLibs; ++i) {
      if (ctx->libs[i].hash == h && ctx->libs[i].len == msl_len) {
        lib = ctx->libs[i].lib;
        break;
      }
    }
    NSError *err = nil;
    if (!lib) {
      NSString *srcStr = [[NSString alloc] initWithBytes:msl_src length:msl_len encoding:NSUTF8StringEncoding];
      if (!srcStr) return "MSL source is not valid UTF-8";
      MTLCompileOptions *opts = [[MTLCompileOptions alloc] init];
      opts.mathMode = MTLMathModeFast;
      lib = [ctx->dev newLibraryWithSource:srcStr options:opts error:&err];
      if (!lib) {
        return set_err("Metal shader compile failed: %s", [[err localizedDescription] UTF8String]);
      }
      if (ctx->numLibs < MAX_LIBS) {
        ctx->libs[ctx->numLibs++] = (CachedLib){ h, msl_len, lib };
      }
    }

    NSString *fnName = [[NSString alloc] initWithBytes:entry_name length:entry_len encoding:NSUTF8StringEncoding];
    id<MTLFunction> fn = [lib newFunctionWithName:fnName];
    if (!fn) {
      return set_err("Metal entry function not found: %s", [fnName UTF8String]);
    }
    id<MTLComputePipelineState> pso = [ctx->dev newComputePipelineStateWithFunction:fn error:&err];
    if (!pso) {
      return set_err("Metal PSO creation failed: %s", [[err localizedDescription] UTF8String]);
    }

    ctx->psos[psoIdx].srcHash = h;
    memcpy(ctx->psos[psoIdx].entry, entry_name, entry_len);
    ctx->psos[psoIdx].entry[entry_len] = '\0';
    ctx->psos[psoIdx].pso = pso;
    *out_slot = psoIdx;
    return "";
  }
}

static inline int read_u32_le(const unsigned char *buf, size_t len, size_t *pos, uint32_t *out) {
  if (*pos + 4 > len) return 0;
  const unsigned char *p = buf + *pos;
  *out = (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
  *pos += 4;
  return 1;
}

static const char *write_png_from_buffer(
    const unsigned char *raw, size_t avail, uint32_t w, uint32_t h, uint32_t fmt, const char *path) {
  size_t npix = (size_t)w * (size_t)h;
  unsigned char *rgba8 = (unsigned char *)malloc(npix * 4);
  if (!rgba8) return "out of memory encoding PNG";

  if (fmt == 0) {
    if (avail < npix * 3) { free(rgba8); return "RGB24 buffer smaller than image dimensions"; }
    for (size_t i = 0; i < npix; ++i) {
      rgba8[i * 4 + 0] = raw[i * 3 + 0];
      rgba8[i * 4 + 1] = raw[i * 3 + 1];
      rgba8[i * 4 + 2] = raw[i * 3 + 2];
      rgba8[i * 4 + 3] = 255;
    }
  } else if (fmt == 1) {
    if (avail < npix * 4) { free(rgba8); return "RGBA8 buffer smaller than image dimensions"; }
    memcpy(rgba8, raw, npix * 4);
  } else if (fmt == 2) {
    if (avail < npix * 16) { free(rgba8); return "RGBA32F buffer smaller than image dimensions"; }
    const float *fp = (const float *)raw;
    for (size_t i = 0; i < npix; ++i) {
      for (int c = 0; c < 3; ++c) {
        float v = fp[i * 4 + c];
        if (!(v > 0.0f)) v = 0.0f;
        if (v > 1.0f) v = 1.0f;
        float s = (v <= 0.0031308f) ? (12.92f * v) : (1.055f * powf(v, 1.0f / 2.4f) - 0.055f);
        int q = (int)(s * 255.0f + 0.5f);
        rgba8[i * 4 + c] = (unsigned char)(q < 0 ? 0 : (q > 255 ? 255 : q));
      }
      rgba8[i * 4 + 3] = 255;
    }
  } else {
    free(rgba8);
    return "unsupported PNG source format";
  }

  CGColorSpaceRef cs = CGColorSpaceCreateWithName(kCGColorSpaceSRGB);
  CGContextRef cg = CGBitmapContextCreate(
      rgba8, w, h, 8, (size_t)w * 4, cs,
      (CGBitmapInfo)kCGImageAlphaPremultipliedLast | kCGBitmapByteOrder32Big);
  CGImageRef img = cg ? CGBitmapContextCreateImage(cg) : NULL;
  NSString *nsPath = [NSString stringWithUTF8String:path];
  NSURL *url = nsPath ? [NSURL fileURLWithPath:nsPath] : nil;
  CGImageDestinationRef dest = (img && url)
      ? CGImageDestinationCreateWithURL((__bridge CFURLRef)url, CFSTR("public.png"), 1, NULL)
      : NULL;
  bool ok = false;
  if (dest) {
    CGImageDestinationAddImage(dest, img, NULL);
    ok = CGImageDestinationFinalize(dest);
    CFRelease(dest);
  }
  if (img) CGImageRelease(img);
  if (cg) CGContextRelease(cg);
  if (cs) CGColorSpaceRelease(cs);
  free(rgba8);
  return ok ? "" : "failed to write PNG file";
}

#define FLUSH_CMD_BUF() do {                                                       \
  if (cenc) { [cenc endEncoding]; cenc = nil; }                                    \
  if (aenc) { [aenc endEncoding]; aenc = nil; }                                    \
  if (cmd) {                                                                       \
    [cmd commit];                                                                  \
    [cmd waitUntilCompleted];                                                      \
    if ([cmd error]) {                                                             \
      return set_err("Metal command execution error: %s",                          \
                     [[[cmd error] localizedDescription] UTF8String]);             \
    }                                                                              \
    gpu_ms += ([cmd GPUEndTime] - [cmd GPUStartTime]) * 1000.0;                    \
    cmd = nil;                                                                     \
  }                                                                                \
} while (0)

__attribute__((visibility("default")))
const char *mlf_darwin_gpu_submit_graph(
    int64_t raw_dev,
    const unsigned char *cmd_bytes, size_t array_len, int64_t cmd_len,
    double *out_gpu_ms) {
  @autoreleasepool {
    *out_gpu_ms = 0.0;
    GpuContext *ctx = get_ctx(raw_dev);
    if (!ctx) return "invalid GPU context";
    if (!cmd_bytes || cmd_len < 8 || (uint64_t)cmd_len > array_len) {
      return "RenderGraph command buffer slice out of bounds";
    }
    size_t len = (size_t)cmd_len;
    size_t pos = 0;
    uint32_t magic = 0, ncmds = 0;
    if (!read_u32_le(cmd_bytes, len, &pos, &magic) ||
        !read_u32_le(cmd_bytes, len, &pos, &ncmds) ||
        magic != MLF_GRAPH_MAGIC) {
      return "invalid RenderGraph header magic";
    }

    double gpu_ms = 0.0;
    id<MTLCommandBuffer> cmd = nil;
    id<MTLComputeCommandEncoder> cenc = nil;
    id<MTLAccelerationStructureCommandEncoder> aenc = nil;

    for (uint32_t ci = 0; ci < ncmds; ++ci) {
      uint32_t op = 0;
      if (!read_u32_le(cmd_bytes, len, &pos, &op)) {
        FLUSH_CMD_BUF();
        return "truncated RenderGraph command opcode";
      }

      if (op == OP_BUILD_STATIC_BLAS) {
        uint32_t bSlot, pSlot, pOff, stride, tris;
        if (!read_u32_le(cmd_bytes, len, &pos, &bSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &pSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &pOff) ||
            !read_u32_le(cmd_bytes, len, &pos, &stride) ||
            !read_u32_le(cmd_bytes, len, &pos, &tris)) {
          FLUSH_CMD_BUF();
          return "truncated OP_BUILD_STATIC_BLAS";
        }
        if (bSlot == 0 || bSlot >= MAX_BLAS) { FLUSH_CMD_BUF(); return "BLAS slot out of range"; }
        if (pSlot == 0 || pSlot >= MAX_BUFFERS || !ctx->buffers[pSlot]) {
          FLUSH_CMD_BUF();
          return "OP_BUILD_STATIC_BLAS vertex buffer unbound";
        }
        id<MTLBuffer> vbuf = (tris > 0) ? ctx->buffers[pSlot] : ctx->dummyZeroTriBuf;
        uint32_t safeTris = (tris > 0) ? tris : 1u;
        uint32_t safeOff = (tris > 0) ? pOff : 0u;
        uint32_t safeStride = (stride >= 12) ? stride : 12u;

        MTLAccelerationStructureTriangleGeometryDescriptor *g =
            [MTLAccelerationStructureTriangleGeometryDescriptor descriptor];
        g.vertexBuffer = vbuf;
        g.vertexBufferOffset = safeOff;
        g.vertexFormat = MTLAttributeFormatFloat3;
        g.vertexStride = safeStride;
        g.triangleCount = safeTris;
        g.opaque = YES;
        MTLPrimitiveAccelerationStructureDescriptor *d =
            [MTLPrimitiveAccelerationStructureDescriptor descriptor];
        d.geometryDescriptors = @[g];
        d.usage = MTLAccelerationStructureUsageNone;
        ensure_blas_storage(ctx->dev, &ctx->blas[bSlot], d);

        if (cenc) { [cenc endEncoding]; cenc = nil; }
        if (!cmd) cmd = [ctx->queue commandBuffer];
        if (!aenc) aenc = [cmd accelerationStructureCommandEncoder];
        [aenc buildAccelerationStructure:ctx->blas[bSlot].as
                              descriptor:d
                           scratchBuffer:ctx->blas[bSlot].scratch
                     scratchBufferOffset:0];

      } else if (op == OP_BUILD_MOTION_BLAS) {
        uint32_t bSlot, p0Slot, p1Slot, pOff, stride, tris;
        if (!read_u32_le(cmd_bytes, len, &pos, &bSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &p0Slot) ||
            !read_u32_le(cmd_bytes, len, &pos, &p1Slot) ||
            !read_u32_le(cmd_bytes, len, &pos, &pOff) ||
            !read_u32_le(cmd_bytes, len, &pos, &stride) ||
            !read_u32_le(cmd_bytes, len, &pos, &tris)) {
          FLUSH_CMD_BUF();
          return "truncated OP_BUILD_MOTION_BLAS";
        }
        if (bSlot == 0 || bSlot >= MAX_BLAS) { FLUSH_CMD_BUF(); return "Motion BLAS slot out of range"; }
        if (p0Slot == 0 || p0Slot >= MAX_BUFFERS || !ctx->buffers[p0Slot] ||
            p1Slot == 0 || p1Slot >= MAX_BUFFERS || !ctx->buffers[p1Slot]) {
          FLUSH_CMD_BUF();
          return "OP_BUILD_MOTION_BLAS keyframe buffer unbound";
        }
        id<MTLBuffer> vb0 = (tris > 0) ? ctx->buffers[p0Slot] : ctx->dummyZeroTriBuf;
        id<MTLBuffer> vb1 = (tris > 0) ? ctx->buffers[p1Slot] : ctx->dummyZeroTriBuf;
        uint32_t safeTris = (tris > 0) ? tris : 1u;
        uint32_t safeOff = (tris > 0) ? pOff : 0u;
        uint32_t safeStride = (stride >= 12) ? stride : 12u;

        MTLMotionKeyframeData *kf0 = [MTLMotionKeyframeData data];
        kf0.buffer = vb0; kf0.offset = safeOff;
        MTLMotionKeyframeData *kf1 = [MTLMotionKeyframeData data];
        kf1.buffer = vb1; kf1.offset = safeOff;
        MTLAccelerationStructureMotionTriangleGeometryDescriptor *g =
            [MTLAccelerationStructureMotionTriangleGeometryDescriptor descriptor];
        g.vertexBuffers = @[kf0, kf1];
        g.vertexFormat = MTLAttributeFormatFloat3;
        g.vertexStride = safeStride;
        g.triangleCount = safeTris;
        g.opaque = YES;
        MTLPrimitiveAccelerationStructureDescriptor *d =
            [MTLPrimitiveAccelerationStructureDescriptor descriptor];
        d.geometryDescriptors = @[g];
        d.usage = MTLAccelerationStructureUsageNone;
        d.motionStartBorderMode = MTLMotionBorderModeClamp;
        d.motionEndBorderMode = MTLMotionBorderModeClamp;
        d.motionStartTime = 0.0f;
        d.motionEndTime = 1.0f;
        d.motionKeyframeCount = 2;
        ensure_blas_storage(ctx->dev, &ctx->blas[bSlot], d);

        if (cenc) { [cenc endEncoding]; cenc = nil; }
        if (!cmd) cmd = [ctx->queue commandBuffer];
        if (!aenc) aenc = [cmd accelerationStructureCommandEncoder];
        [aenc buildAccelerationStructure:ctx->blas[bSlot].as
                              descriptor:d
                           scratchBuffer:ctx->blas[bSlot].scratch
                     scratchBufferOffset:0];

      } else if (op == OP_COMPUTE) {
        uint32_t psoSlot, gx, gy, gz, tx, ty, tz, tileMaxPix, tileBindIdx, tileExtra;
        uint32_t nBufs = 0, nInlines = 0, nTexs = 0;
        if (!read_u32_le(cmd_bytes, len, &pos, &psoSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &gx) ||
            !read_u32_le(cmd_bytes, len, &pos, &gy) ||
            !read_u32_le(cmd_bytes, len, &pos, &gz) ||
            !read_u32_le(cmd_bytes, len, &pos, &tx) ||
            !read_u32_le(cmd_bytes, len, &pos, &ty) ||
            !read_u32_le(cmd_bytes, len, &pos, &tz) ||
            !read_u32_le(cmd_bytes, len, &pos, &tileMaxPix) ||
            !read_u32_le(cmd_bytes, len, &pos, &tileBindIdx) ||
            !read_u32_le(cmd_bytes, len, &pos, &tileExtra) ||
            !read_u32_le(cmd_bytes, len, &pos, &nBufs)) {
          FLUSH_CMD_BUF();
          return "truncated OP_COMPUTE header";
        }
        if (psoSlot == 0 || psoSlot >= MAX_PSOS || !ctx->psos[psoSlot].pso) {
          FLUSH_CMD_BUF();
          return "OP_COMPUTE references unbound PSO slot";
        }
        if (nBufs > 64 || pos + (size_t)nBufs * 12 > len) {
          FLUSH_CMD_BUF();
          return "invalid OP_COMPUTE buffer binding list";
        }
        size_t bufBindsPos = pos;
        pos += (size_t)nBufs * 12;

        if (!read_u32_le(cmd_bytes, len, &pos, &nInlines) || nInlines > 32) {
          FLUSH_CMD_BUF();
          return "invalid OP_COMPUTE inline uniform count";
        }
        size_t inlinePos = pos;
        for (uint32_t ii = 0; ii < nInlines; ++ii) {
          uint32_t bIdx = 0, bLen = 0;
          if (!read_u32_le(cmd_bytes, len, &pos, &bIdx) ||
              !read_u32_le(cmd_bytes, len, &pos, &bLen) || bLen > 4096) {
            FLUSH_CMD_BUF();
            return "invalid OP_COMPUTE inline uniform entry";
          }
          size_t padded = ((size_t)bLen + 3u) & ~3u;
          if (pos + padded > len) { FLUSH_CMD_BUF(); return "truncated OP_COMPUTE inline data"; }
          pos += padded;
        }

        if (!read_u32_le(cmd_bytes, len, &pos, &nTexs) || nTexs > 32 || pos + (size_t)nTexs * 8 > len) {
          FLUSH_CMD_BUF();
          return "invalid OP_COMPUTE texture binding count";
        }
        size_t texPos = pos;
        pos += (size_t)nTexs * 8;

        if (gx == 0 || gy == 0 || gz == 0 || tx == 0 || ty == 0 || tz == 0) {
          continue;
        }

        /* Validate all referenced resources upfront */
        size_t chk = bufBindsPos;
        for (uint32_t bi = 0; bi < nBufs; ++bi) {
          uint32_t bindIdx = 0, slotKind = 0, bOff = 0;
          read_u32_le(cmd_bytes, len, &chk, &bindIdx);
          read_u32_le(cmd_bytes, len, &chk, &slotKind);
          read_u32_le(cmd_bytes, len, &chk, &bOff);
          uint32_t s = slotKind & 0xFFFFu;
          if (slotKind & 0x80000000u) {
            if (s == 0 || s >= MAX_BLAS || !ctx->blas[s].as) {
              FLUSH_CMD_BUF();
              return "OP_COMPUTE references unbuilt BLAS slot";
            }
          } else {
            if (s == 0 || s >= MAX_BUFFERS || !ctx->buffers[s]) {
              FLUSH_CMD_BUF();
              return "OP_COMPUTE references unbound buffer slot";
            }
          }
        }
        chk = texPos;
        for (uint32_t ti = 0; ti < nTexs; ++ti) {
          uint32_t tIdx = 0, tSlot = 0;
          read_u32_le(cmd_bytes, len, &chk, &tIdx);
          read_u32_le(cmd_bytes, len, &chk, &tSlot);
          if (tSlot == 0 || tSlot >= MAX_TEXTURES || !ctx->textures[tSlot]) {
            FLUSH_CMD_BUF();
            return "OP_COMPUTE references unbound texture slot";
          }
        }

        if (tileMaxPix > 0) {
          /* Watchdog-safe strip-tiled 2D dispatch: enqueue all strip command buffers
           * back-to-back on the serial MTLCommandQueue and wait once at the end. */
          FLUSH_CMD_BUF();
          uint32_t stripH = tileMaxPix / gx;
          if (stripH < 32u) stripH = 32u;
          stripH = ((stripH + ty - 1u) / ty) * ty;
          if (stripH > gy) stripH = gy;

          id<MTLCommandBuffer> stripCmds[128];
          uint32_t nStrips = 0;

          for (uint32_t y0 = 0; y0 < gy; y0 += stripH) {
            uint32_t curH = (y0 + stripH <= gy) ? stripH : (gy - y0);
            uint32_t rcfg[4] = { gx, gy, y0, tileExtra };
            id<MTLCommandBuffer> tcmd = [ctx->queue commandBuffer];
            id<MTLComputeCommandEncoder> tenc = [tcmd computeCommandEncoder];
            [tenc setComputePipelineState:ctx->psos[psoSlot].pso];

            size_t pB = bufBindsPos;
            for (uint32_t bi = 0; bi < nBufs; ++bi) {
              uint32_t bindIdx = 0, slotKind = 0, bOff = 0;
              read_u32_le(cmd_bytes, len, &pB, &bindIdx);
              read_u32_le(cmd_bytes, len, &pB, &slotKind);
              read_u32_le(cmd_bytes, len, &pB, &bOff);
              uint32_t s = slotKind & 0xFFFFu;
              if (slotKind & 0x80000000u) {
                [tenc setAccelerationStructure:ctx->blas[s].as atBufferIndex:bindIdx];
              } else {
                [tenc setBuffer:ctx->buffers[s] offset:bOff atIndex:bindIdx];
              }
            }
            size_t pI = inlinePos;
            for (uint32_t ii = 0; ii < nInlines; ++ii) {
              uint32_t bIdx = 0, bLen = 0;
              read_u32_le(cmd_bytes, len, &pI, &bIdx);
              read_u32_le(cmd_bytes, len, &pI, &bLen);
              [tenc setBytes:cmd_bytes + pI length:bLen atIndex:bIdx];
              pI += ((size_t)bLen + 3u) & ~3u;
            }
            [tenc setBytes:rcfg length:sizeof(rcfg) atIndex:tileBindIdx];

            size_t pT = texPos;
            for (uint32_t ti = 0; ti < nTexs; ++ti) {
              uint32_t tIdx = 0, tSlot = 0;
              read_u32_le(cmd_bytes, len, &pT, &tIdx);
              read_u32_le(cmd_bytes, len, &pT, &tSlot);
              [tenc setTexture:ctx->textures[tSlot] atIndex:tIdx];
            }
            [tenc dispatchThreads:MTLSizeMake(gx, curH, gz)
            threadsPerThreadgroup:MTLSizeMake(tx, ty, tz)];
            [tenc endEncoding];
            [tcmd commit];
            if (nStrips < 128u) {
              stripCmds[nStrips++] = tcmd;
            } else {
              [tcmd waitUntilCompleted];
              if ([tcmd error]) {
                return set_err("Metal tiled compute error: %s",
                               [[[tcmd error] localizedDescription] UTF8String]);
              }
              gpu_ms += ([tcmd GPUEndTime] - [tcmd GPUStartTime]) * 1000.0;
            }
          }
          if (nStrips > 0u) {
            [stripCmds[nStrips - 1u] waitUntilCompleted];
            for (uint32_t si = 0; si < nStrips; ++si) {
              if ([stripCmds[si] error]) {
                return set_err("Metal tiled compute error: %s",
                               [[[stripCmds[si] error] localizedDescription] UTF8String]);
              }
            }
            gpu_ms += ([stripCmds[nStrips - 1u] GPUEndTime] - [stripCmds[0] GPUStartTime]) * 1000.0;
          }
        } else {
          if (aenc) { [aenc endEncoding]; aenc = nil; }
          if (!cmd) cmd = [ctx->queue commandBuffer];
          if (!cenc) cenc = [cmd computeCommandEncoder];
          [cenc setComputePipelineState:ctx->psos[psoSlot].pso];

          size_t pB = bufBindsPos;
          for (uint32_t bi = 0; bi < nBufs; ++bi) {
            uint32_t bindIdx = 0, slotKind = 0, bOff = 0;
            read_u32_le(cmd_bytes, len, &pB, &bindIdx);
            read_u32_le(cmd_bytes, len, &pB, &slotKind);
            read_u32_le(cmd_bytes, len, &pB, &bOff);
            uint32_t s = slotKind & 0xFFFFu;
            if (slotKind & 0x80000000u) {
              [cenc setAccelerationStructure:ctx->blas[s].as atBufferIndex:bindIdx];
            } else {
              [cenc setBuffer:ctx->buffers[s] offset:bOff atIndex:bindIdx];
            }
          }
          size_t pI = inlinePos;
          for (uint32_t ii = 0; ii < nInlines; ++ii) {
            uint32_t bIdx = 0, bLen = 0;
            read_u32_le(cmd_bytes, len, &pI, &bIdx);
            read_u32_le(cmd_bytes, len, &pI, &bLen);
            [cenc setBytes:cmd_bytes + pI length:bLen atIndex:bIdx];
            pI += ((size_t)bLen + 3u) & ~3u;
          }
          size_t pT = texPos;
          for (uint32_t ti = 0; ti < nTexs; ++ti) {
            uint32_t tIdx = 0, tSlot = 0;
            read_u32_le(cmd_bytes, len, &pT, &tIdx);
            read_u32_le(cmd_bytes, len, &pT, &tSlot);
            [cenc setTexture:ctx->textures[tSlot] atIndex:tIdx];
          }
          [cenc dispatchThreads:MTLSizeMake(gx, gy, gz)
          threadsPerThreadgroup:MTLSizeMake(tx, ty, tz)];
        }

      } else if (op == OP_OIDN_DENOISE) {
        uint32_t w, h, cSlot, aSlot, nSlot, oSlot;
        if (!read_u32_le(cmd_bytes, len, &pos, &w) ||
            !read_u32_le(cmd_bytes, len, &pos, &h) ||
            !read_u32_le(cmd_bytes, len, &pos, &cSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &aSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &nSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &oSlot)) {
          FLUSH_CMD_BUF();
          return "truncated OP_OIDN_DENOISE";
        }
        FLUSH_CMD_BUF();
        if (!ctx->oidnDev) {
          if (!ensure_oidn_loaded()) return "OIDN requested in RenderGraph but libOpenImageDenoise is unavailable";
          id<MTLCommandQueue> qArr[1] = { ctx->queue };
          ctx->oidnDev = g_oidn.newMetalDevice(qArr, 1);
          g_oidn.commitDevice(ctx->oidnDev);
          const char *oerr = NULL;
          if (!ctx->oidnDev || g_oidn.getDeviceError(ctx->oidnDev, &oerr) != 0) {
            return set_err("OIDN lazy init failed: %s", oerr ? oerr : "unknown");
          }
        }
        if (cSlot == 0 || cSlot >= MAX_BUFFERS || !ctx->buffers[cSlot] ||
            aSlot == 0 || aSlot >= MAX_BUFFERS || !ctx->buffers[aSlot] ||
            nSlot == 0 || nSlot >= MAX_BUFFERS || !ctx->buffers[nSlot] ||
            oSlot == 0 || oSlot >= MAX_BUFFERS || !ctx->buffers[oSlot]) {
          return "OP_OIDN_DENOISE references unbound AOV buffer slot";
        }
        id<MTLBuffer> bCol = ctx->buffers[cSlot];
        id<MTLBuffer> bAlb = ctx->buffers[aSlot];
        id<MTLBuffer> bNrm = ctx->buffers[nSlot];
        id<MTLBuffer> bOut = ctx->buffers[oSlot];

        if (!ctx->oidnFilter || ctx->oidnW != w || ctx->oidnH != h ||
            ctx->oidnColPtr != (__bridge const void *)bCol ||
            ctx->oidnAlbPtr != (__bridge const void *)bAlb ||
            ctx->oidnNrmPtr != (__bridge const void *)bNrm ||
            ctx->oidnOutPtr != (__bridge const void *)bOut) {
          release_oidn_filter(ctx);
          ctx->oidnColor  = g_oidn.newSharedBuffer(ctx->oidnDev, bCol);
          ctx->oidnAlbedo = g_oidn.newSharedBuffer(ctx->oidnDev, bAlb);
          ctx->oidnNormal = g_oidn.newSharedBuffer(ctx->oidnDev, bNrm);
          ctx->oidnOut    = g_oidn.newSharedBuffer(ctx->oidnDev, bOut);
          ctx->oidnFilter = g_oidn.newFilter(ctx->oidnDev, "RT");
          size_t stride = 16, rowStride = (size_t)w * 16;
          g_oidn.setFilterImage(ctx->oidnFilter, "color",  ctx->oidnColor,  MLF_OIDN_FORMAT_FLOAT3, w, h, 0, stride, rowStride);
          g_oidn.setFilterImage(ctx->oidnFilter, "albedo", ctx->oidnAlbedo, MLF_OIDN_FORMAT_FLOAT3, w, h, 0, stride, rowStride);
          g_oidn.setFilterImage(ctx->oidnFilter, "normal", ctx->oidnNormal, MLF_OIDN_FORMAT_FLOAT3, w, h, 0, stride, rowStride);
          g_oidn.setFilterImage(ctx->oidnFilter, "output", ctx->oidnOut,    MLF_OIDN_FORMAT_FLOAT3, w, h, 0, stride, rowStride);
          g_oidn.setFilterBool(ctx->oidnFilter, "hdr", true);
          g_oidn.setFilterBool(ctx->oidnFilter, "cleanAux", true);
          if (g_oidn.setFilterInt) {
            const char *qEnv = getenv("MLF_OIDN_QUALITY");
            int oidnQual = (qEnv && *qEnv) ? atoi(qEnv) : 5; /* 5 = OIDN_QUALITY_BALANCED */
            g_oidn.setFilterInt(ctx->oidnFilter, "quality", oidnQual);
          }
          g_oidn.commitFilter(ctx->oidnFilter);
          /* Pre-warm OIDN Metal convolution pipelines once on filter creation */
          g_oidn.executeFilter(ctx->oidnFilter);
          ctx->oidnW = w; ctx->oidnH = h;
          ctx->oidnColPtr = (__bridge const void *)bCol;
          ctx->oidnAlbPtr = (__bridge const void *)bAlb;
          ctx->oidnNrmPtr = (__bridge const void *)bNrm;
          ctx->oidnOutPtr = (__bridge const void *)bOut;
        }
        CFAbsoluteTime t0 = CFAbsoluteTimeGetCurrent();
        g_oidn.executeFilter(ctx->oidnFilter);
        const char *oerr = NULL;
        if (g_oidn.getDeviceError(ctx->oidnDev, &oerr) != 0) {
          return set_err("OIDN execute error: %s", oerr ? oerr : "unknown");
        }
        gpu_ms += (CFAbsoluteTimeGetCurrent() - t0) * 1000.0;

      } else if (op == OP_WRITE_PNG) {
        uint32_t bSlot, bOff, w, h, fmt, pLen;
        if (!read_u32_le(cmd_bytes, len, &pos, &bSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &bOff) ||
            !read_u32_le(cmd_bytes, len, &pos, &w) ||
            !read_u32_le(cmd_bytes, len, &pos, &h) ||
            !read_u32_le(cmd_bytes, len, &pos, &fmt) ||
            !read_u32_le(cmd_bytes, len, &pos, &pLen) || pLen == 0 || pLen >= 1024) {
          FLUSH_CMD_BUF();
          return "invalid OP_WRITE_PNG header";
        }
        size_t padded = ((size_t)pLen + 3u) & ~3u;
        if (pos + padded > len) { FLUSH_CMD_BUF(); return "truncated OP_WRITE_PNG path"; }
        char path[1024];
        memcpy(path, cmd_bytes + pos, pLen);
        path[pLen] = '\0';
        pos += padded;

        FLUSH_CMD_BUF();
        if (bSlot == 0 || bSlot >= MAX_BUFFERS || !ctx->buffers[bSlot] || ctx->bufferPrivate[bSlot]) {
          return "OP_WRITE_PNG requires a bound Shared MTLBuffer";
        }
        id<MTLBuffer> buf = ctx->buffers[bSlot];
        if ((size_t)bOff >= [buf length]) return "OP_WRITE_PNG buffer offset out of bounds";
        const char *perr = write_png_from_buffer(
            (const unsigned char *)[buf contents] + bOff,
            [buf length] - (size_t)bOff, w, h, fmt, path);
        if (perr && *perr) return perr;

      } else if (op == OP_STREAM_FILE) {
        uint32_t bSlot, bOff, bLen, mode, pLen;
        if (!read_u32_le(cmd_bytes, len, &pos, &bSlot) ||
            !read_u32_le(cmd_bytes, len, &pos, &bOff) ||
            !read_u32_le(cmd_bytes, len, &pos, &bLen) ||
            !read_u32_le(cmd_bytes, len, &pos, &mode) ||
            !read_u32_le(cmd_bytes, len, &pos, &pLen) || pLen >= 1024) {
          FLUSH_CMD_BUF();
          return "invalid OP_STREAM_FILE header";
        }
        size_t padded = ((size_t)pLen + 3u) & ~3u;
        if (pos + padded > len) { FLUSH_CMD_BUF(); return "truncated OP_STREAM_FILE path"; }
        char path[1024];
        if (pLen > 0) memcpy(path, cmd_bytes + pos, pLen);
        path[pLen] = '\0';
        pos += padded;

        FLUSH_CMD_BUF();
        if (mode == 2) {
          if (ctx->streamFp) {
            fflush(ctx->streamFp);
            fclose(ctx->streamFp);
            ctx->streamFp = NULL;
            ctx->streamPath[0] = '\0';
          }
          continue;
        }
        if (bSlot == 0 || bSlot >= MAX_BUFFERS || !ctx->buffers[bSlot] || ctx->bufferPrivate[bSlot]) {
          return "OP_STREAM_FILE requires a bound Shared MTLBuffer";
        }
        id<MTLBuffer> buf = ctx->buffers[bSlot];
        if ((size_t)bOff + (size_t)bLen > [buf length]) {
          return "OP_STREAM_FILE slice exceeds MTLBuffer length";
        }
        if (mode == 0) {
          if (ctx->streamFp && strcmp(ctx->streamPath, path) == 0) {
            fclose(ctx->streamFp);
            ctx->streamFp = NULL;
          }
          FILE *fp = fopen(path, "wb");
          if (!fp) return "OP_STREAM_FILE failed to open output file";
          size_t wr = fwrite((const unsigned char *)[buf contents] + bOff, 1, bLen, fp);
          fclose(fp);
          if (wr != bLen) return "OP_STREAM_FILE short write";
        } else {
          if (!ctx->streamFp || strcmp(ctx->streamPath, path) != 0 || mode == 3) {
            if (ctx->streamFp) fclose(ctx->streamFp);
            ctx->streamFp = fopen(path, (mode == 3) ? "wb" : "ab");
            if (!ctx->streamFp) return "OP_STREAM_FILE failed to open stream file";
            setvbuf(ctx->streamFp, NULL, _IOFBF, 16 * 1024 * 1024);
            snprintf(ctx->streamPath, sizeof(ctx->streamPath), "%s", path);
          }
          size_t wr = fwrite((const unsigned char *)[buf contents] + bOff, 1, bLen, ctx->streamFp);
          if (wr != bLen) return "OP_STREAM_FILE stream write failed";
        }

      } else {
        FLUSH_CMD_BUF();
        return "unknown RenderGraph opcode";
      }
    }

    FLUSH_CMD_BUF();
    *out_gpu_ms = gpu_ms;
    return "";
  }
}

__attribute__((visibility("default")))
const char *mlf_darwin_gpu_release(int64_t raw_dev, int64_t target) {
  @autoreleasepool {
    GpuContext *ctx = get_ctx(raw_dev);
    if (!ctx) return "invalid GPU context";
    if (target == 0) {
      destroy_context(ctx);
      free(ctx);
      g_ctxs[raw_dev - 1] = NULL;
      return "";
    }
    int kind = (int)((target >> 16) & 0xFF);
    int slot = (int)(target & 0xFFFF);
    if (kind == 1 && slot > 0 && slot < MAX_BUFFERS) {
      ctx->buffers[slot] = nil;
    } else if (kind == 2 && slot > 0 && slot < MAX_TEXTURES) {
      ctx->textures[slot] = nil;
    } else if (kind == 3 && slot > 0 && slot < MAX_BLAS) {
      ctx->blas[slot].as = nil;
      ctx->blas[slot].scratch = nil;
      ctx->blas[slot].asCap = ctx->blas[slot].scratchCap = 0;
    } else if (kind == 4 && slot > 0 && slot < MAX_PSOS) {
      ctx->psos[slot].pso = nil;
    }
    return "";
  }
}

static inline uint16_t float_to_half_bits(float f) {
  __fp16 h = (__fp16)f;
  uint16_t bits = 0;
  memcpy(&bits, &h, sizeof(bits));
  return bits;
}

__attribute__((visibility("default")))
const char *mlf_darwin_decode_image_rgba(
    const unsigned char *enc_bytes, size_t array_len,
    int64_t offset, int64_t byte_len, int64_t target_format,
    int64_t *out_w, int64_t *out_h,
    unsigned char **out_pixels, size_t *out_pixel_bytes) {
  @autoreleasepool {
    *out_w = 0; *out_h = 0; *out_pixels = NULL; *out_pixel_bytes = 0;
    if (!enc_bytes || offset < 0 || byte_len <= 0 ||
        (uint64_t)offset > array_len || (uint64_t)byte_len > array_len - (uint64_t)offset) {
      return "decodeImageRgbaOrError input slice out of bounds";
    }
    if (target_format < 0 || target_format > 2) {
      return "decodeImageRgbaOrError unsupported format (expected 0=RGBA8, 1=RGBA16F, 2=RGBA32F)";
    }

    CFDataRef data = CFDataCreateWithBytesNoCopy(
        kCFAllocatorDefault, enc_bytes + offset, (CFIndex)byte_len, kCFAllocatorNull);
    if (!data) return "CFData creation failed";
    CGImageSourceRef src = CGImageSourceCreateWithData(data, NULL);
    CFRelease(data);
    if (!src) return "failed to create CGImageSource";
    CGImageRef img = CGImageSourceCreateImageAtIndex(src, 0, NULL);
    CFRelease(src);
    if (!img) return "failed to decode image";

    size_t w = CGImageGetWidth(img);
    size_t h = CGImageGetHeight(img);
    if (w == 0 || h == 0 || w > 16384 || h > 16384) {
      CGImageRelease(img);
      return "decoded image dimensions out of range";
    }
    size_t npix = w * h;
    unsigned char *rgba8 = (unsigned char *)calloc(npix, 4);
    if (!rgba8) { CGImageRelease(img); return "out of memory decoding image"; }

    CGColorSpaceRef cs = CGColorSpaceCreateWithName(kCGColorSpaceSRGB);
    CGContextRef cg = CGBitmapContextCreate(
        rgba8, w, h, 8, w * 4, cs,
        (CGBitmapInfo)kCGImageAlphaPremultipliedLast | kCGBitmapByteOrder32Big);
    if (cs) CGColorSpaceRelease(cs);
    if (!cg) {
      free(rgba8);
      CGImageRelease(img);
      return "CGBitmapContext creation failed";
    }
    CGContextDrawImage(cg, CGRectMake(0, 0, (CGFloat)w, (CGFloat)h), img);
    CGContextRelease(cg);
    CGImageRelease(img);

    if (target_format == 0) {
      *out_w = (int64_t)w;
      *out_h = (int64_t)h;
      *out_pixels = rgba8;
      *out_pixel_bytes = npix * 4;
      return "";
    }

    size_t bpp = (target_format == 1) ? 8 : 16;
    unsigned char *out = (unsigned char *)malloc(npix * bpp);
    if (!out) { free(rgba8); return "out of memory converting decoded image"; }

    for (size_t i = 0; i < npix; ++i) {
      float a = (float)rgba8[i * 4 + 3] / 255.0f;
      float invA = (a > 1e-6f) ? (1.0f / a) : 0.0f;
      float lin[4];
      for (int c = 0; c < 3; ++c) {
        float s = ((float)rgba8[i * 4 + c] / 255.0f) * invA;
        if (s > 1.0f) s = 1.0f;
        lin[c] = (s <= 0.04045f) ? (s / 12.92f) : powf((s + 0.055f) / 1.055f, 2.4f);
      }
      lin[3] = a;
      if (target_format == 1) {
        uint16_t *hp = (uint16_t *)(out + i * 8);
        for (int c = 0; c < 4; ++c) hp[c] = float_to_half_bits(lin[c]);
      } else {
        float *fp = (float *)(out + i * 16);
        for (int c = 0; c < 4; ++c) fp[c] = lin[c];
      }
    }
    free(rgba8);
    *out_w = (int64_t)w;
    *out_h = (int64_t)h;
    *out_pixels = out;
    *out_pixel_bytes = npix * bpp;
    return "";
  }
}

__attribute__((visibility("default")))
void mlf_darwin_gpu_shutdown(void) {
  @autoreleasepool {
    for (int i = 0; i < MAX_RAW_DEVICES; ++i) {
      if (g_ctxs[i]) {
        destroy_context(g_ctxs[i]);
        free(g_ctxs[i]);
        g_ctxs[i] = NULL;
      }
    }
  }
}
