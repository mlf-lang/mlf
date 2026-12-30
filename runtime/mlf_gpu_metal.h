/* Pure-C11 generation-checked GPU RenderGraph & image-decode bridge.
 * Preserves pure C11 libmlf_runtime_{core,sys}.a archives with zero mandatory
 * Metal or OpenImageDenoise link flags. On Darwin, lazily loads the companion
 * Objective-C ARC bridge (libmlf_gpu_darwin.dylib) via dlopen on first use. */
#ifndef MLF_GPU_METAL_H
#define MLF_GPU_METAL_H

#include <stdint.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>

#if defined(__APPLE__)
#include <dlfcn.h>
#include <mach-o/dyld.h>
#include <limits.h>
#endif

#ifndef MLF_GPU_API
#ifdef MLF_BYTE_API
#define MLF_GPU_API MLF_BYTE_API
#else
#define MLF_GPU_API static inline
#endif
#endif

#ifndef MLF_GPU_LOCK
#ifdef MLF_BYTE_LOCK
#define MLF_GPU_LOCK() MLF_BYTE_LOCK()
#define MLF_GPU_UNLOCK() MLF_BYTE_UNLOCK()
#else
#define MLF_GPU_LOCK() ((void)0)
#define MLF_GPU_UNLOCK() ((void)0)
#endif
#endif

/* Buffer operation modes packed in ((mode & 0xFF) << 16) | (slot & 0xFFFF). */
#define MLF_GPU_BUF_UPLOAD_SHARED 0
#define MLF_GPU_BUF_ALLOC_SHARED  1
#define MLF_GPU_BUF_ALLOC_PRIVATE 2
#define MLF_GPU_BUF_READBACK      3

/* C ABI exported by runtime/mlf_gpu_darwin.m (libmlf_gpu_darwin.dylib). */
typedef const char *(*mlf_darwin_device_new_fn)(int64_t flags, int64_t *out_raw_id);
typedef const char *(*mlf_darwin_buffer_fn)(
    int64_t raw_dev, int64_t slot_and_flags,
    unsigned char *bytes, size_t array_len,
    int64_t offset, int64_t byte_len, int64_t *out_slot);
typedef const char *(*mlf_darwin_texture_fn)(
    int64_t raw_dev, int64_t slot,
    int64_t width, int64_t height, int64_t depth, int64_t pixel_format,
    const unsigned char *bytes, size_t array_len, int64_t offset,
    int64_t *out_slot);
typedef const char *(*mlf_darwin_pipeline_fn)(
    int64_t raw_dev,
    const char *msl_src, size_t msl_len,
    const char *entry_name, size_t entry_len,
    int64_t *out_slot);
typedef const char *(*mlf_darwin_submit_graph_fn)(
    int64_t raw_dev,
    const unsigned char *cmd_bytes, size_t array_len, int64_t cmd_len,
    double *out_gpu_ms);
typedef const char *(*mlf_darwin_release_fn)(int64_t raw_dev, int64_t target);
typedef const char *(*mlf_darwin_decode_image_fn)(
    const unsigned char *enc_bytes, size_t array_len,
    int64_t offset, int64_t byte_len, int64_t target_format,
    int64_t *out_w, int64_t *out_h,
    unsigned char **out_pixels, size_t *out_pixel_bytes);
typedef void (*mlf_darwin_shutdown_fn)(void);

typedef struct {
    int attempted;
    int available;
    const char *load_error;
    void *dylib;
    mlf_darwin_device_new_fn device_new;
    mlf_darwin_buffer_fn buffer_op;
    mlf_darwin_texture_fn texture_op;
    mlf_darwin_pipeline_fn pipeline_op;
    mlf_darwin_submit_graph_fn submit_graph;
    mlf_darwin_release_fn release_op;
    mlf_darwin_decode_image_fn decode_image;
    mlf_darwin_shutdown_fn shutdown_all;
} MlfGpuBridgeTable;

typedef struct {
    int active;
    uint32_t generation;
    int64_t raw_id;
} MlfGpuDevSlot;

#define MLF_GPU_MAX_DEVICES 16

static MlfGpuBridgeTable mlf_gpu_bridge = {0};
static MlfGpuDevSlot mlf_gpu_devices[MLF_GPU_MAX_DEVICES];
static uint32_t mlf_gpu_next_gen = 1;

static inline int mlf_gpu_load_bridge_unlocked(void) {
    if (mlf_gpu_bridge.attempted) return mlf_gpu_bridge.available;
    mlf_gpu_bridge.attempted = 1;
#if !defined(__APPLE__)
    mlf_gpu_bridge.load_error = "Metal GPU runtime is only supported on macOS";
    return 0;
#else
    void *handle = NULL;
    const char *explicit_path = getenv("MLF_GPU_LIB_PATH");
    if (explicit_path && *explicit_path) {
        handle = dlopen(explicit_path, RTLD_NOW | RTLD_LOCAL);
    }
    if (!handle) {
        const char *dir = getenv("MLF_GPU_LIB_DIR");
        if (dir && *dir) {
            char candidate[PATH_MAX];
            int n = snprintf(candidate, sizeof(candidate), "%s/libmlf_gpu_darwin.dylib", dir);
            if (n > 0 && (size_t)n < sizeof(candidate))
                handle = dlopen(candidate, RTLD_NOW | RTLD_LOCAL);
        }
    }
    if (!handle) {
        char exe_buf[PATH_MAX];
        uint32_t cap = (uint32_t)sizeof(exe_buf);
        if (_NSGetExecutablePath(exe_buf, &cap) == 0) {
            char *resolved = realpath(exe_buf, NULL);
            const char *base = resolved ? resolved : exe_buf;
            const char *slash = strrchr(base, '/');
            if (slash) {
                size_t dlen = (size_t)(slash - base);
                char candidate[PATH_MAX];
                if (dlen + 48 < sizeof(candidate)) {
                    memcpy(candidate, base, dlen);
                    strcpy(candidate + dlen, "/libmlf_gpu_darwin.dylib");
                    handle = dlopen(candidate, RTLD_NOW | RTLD_LOCAL);
                }
                if (!handle && dlen + 64 < sizeof(candidate)) {
                    memcpy(candidate, base, dlen);
                    strcpy(candidate + dlen, "/../lib/mlf-runtime/libmlf_gpu_darwin.dylib");
                    handle = dlopen(candidate, RTLD_NOW | RTLD_LOCAL);
                }
                if (!handle && dlen + 64 < sizeof(candidate)) {
                    memcpy(candidate, base, dlen);
                    strcpy(candidate + dlen, "/../../runtime/libmlf_gpu_darwin.dylib");
                    handle = dlopen(candidate, RTLD_NOW | RTLD_LOCAL);
                }
                if (!handle && dlen + 72 < sizeof(candidate)) {
                    memcpy(candidate, base, dlen);
                    strcpy(candidate + dlen, "/../../.mlf-build/lib/libmlf_gpu_darwin.dylib");
                    handle = dlopen(candidate, RTLD_NOW | RTLD_LOCAL);
                }
                if (!handle && dlen + 72 < sizeof(candidate)) {
                    memcpy(candidate, base, dlen);
                    strcpy(candidate + dlen, "/../../../.mlf-build/lib/libmlf_gpu_darwin.dylib");
                    handle = dlopen(candidate, RTLD_NOW | RTLD_LOCAL);
                }
                if (!handle && dlen + 64 < sizeof(candidate)) {
                    memcpy(candidate, base, dlen);
                    strcpy(candidate + dlen, "/../../../runtime/libmlf_gpu_darwin.dylib");
                    handle = dlopen(candidate, RTLD_NOW | RTLD_LOCAL);
                }
            }
            free(resolved);
        }
    }
    if (!handle) {
        handle = dlopen(".mlf-build/lib/libmlf_gpu_darwin.dylib", RTLD_NOW | RTLD_LOCAL);
    }
    if (!handle) {
        handle = dlopen("runtime/libmlf_gpu_darwin.dylib", RTLD_NOW | RTLD_LOCAL);
    }
    if (!handle) {
        handle = dlopen("libmlf_gpu_darwin.dylib", RTLD_NOW | RTLD_LOCAL);
    }
    if (!handle) {
        mlf_gpu_bridge.load_error = "Metal GPU bridge library (libmlf_gpu_darwin.dylib) not found";
        return 0;
    }
    mlf_gpu_bridge.dylib = handle;
    mlf_gpu_bridge.device_new = (mlf_darwin_device_new_fn)dlsym(handle, "mlf_darwin_gpu_device_new");
    mlf_gpu_bridge.buffer_op = (mlf_darwin_buffer_fn)dlsym(handle, "mlf_darwin_gpu_buffer");
    mlf_gpu_bridge.texture_op = (mlf_darwin_texture_fn)dlsym(handle, "mlf_darwin_gpu_texture");
    mlf_gpu_bridge.pipeline_op = (mlf_darwin_pipeline_fn)dlsym(handle, "mlf_darwin_gpu_pipeline");
    mlf_gpu_bridge.submit_graph = (mlf_darwin_submit_graph_fn)dlsym(handle, "mlf_darwin_gpu_submit_graph");
    mlf_gpu_bridge.release_op = (mlf_darwin_release_fn)dlsym(handle, "mlf_darwin_gpu_release");
    mlf_gpu_bridge.decode_image = (mlf_darwin_decode_image_fn)dlsym(handle, "mlf_darwin_decode_image_rgba");
    mlf_gpu_bridge.shutdown_all = (mlf_darwin_shutdown_fn)dlsym(handle, "mlf_darwin_gpu_shutdown");
    if (!mlf_gpu_bridge.device_new || !mlf_gpu_bridge.buffer_op ||
        !mlf_gpu_bridge.texture_op || !mlf_gpu_bridge.pipeline_op ||
        !mlf_gpu_bridge.submit_graph || !mlf_gpu_bridge.release_op ||
        !mlf_gpu_bridge.decode_image || !mlf_gpu_bridge.shutdown_all) {
        dlclose(handle);
        memset(&mlf_gpu_bridge, 0, sizeof(mlf_gpu_bridge));
        mlf_gpu_bridge.attempted = 1;
        mlf_gpu_bridge.load_error = "libmlf_gpu_darwin.dylib symbol table mismatch";
        return 0;
    }
    mlf_gpu_bridge.available = 1;
    mlf_gpu_bridge.load_error = "";
    return 1;
#endif
}

static inline MlfGpuDevSlot *mlf_gpu_resolve_device_unlocked(int64_t token) {
    if (token <= 0) return NULL;
    uint64_t u = (uint64_t)token;
    uint32_t idx = (uint32_t)(u & 0xFFu);
    uint32_t gen = (uint32_t)((u >> 8) & 0x7FFFFFu);
    if (idx >= MLF_GPU_MAX_DEVICES || gen == 0) return NULL;
    MlfGpuDevSlot *slot = &mlf_gpu_devices[idx];
    if (!slot->active || slot->generation != gen) return NULL;
    return slot;
}

MLF_GPU_API void mlf_gpu_cleanup(void) {
    MLF_GPU_LOCK();
    for (int i = 0; i < MLF_GPU_MAX_DEVICES; ++i) {
        mlf_gpu_devices[i].active = 0;
        mlf_gpu_devices[i].raw_id = 0;
    }
    if (mlf_gpu_bridge.available && mlf_gpu_bridge.shutdown_all) {
        mlf_gpu_bridge.shutdown_all();
    }
    MLF_GPU_UNLOCK();
}

MLF_GPU_API const char *mlf_gpu_device_new(int64_t flags, int64_t *out_handle) {
    *out_handle = 0;
    MLF_GPU_LOCK();
    if (!mlf_gpu_load_bridge_unlocked()) {
        const char *err = mlf_gpu_bridge.load_error;
        MLF_GPU_UNLOCK();
        return err;
    }
    int free_idx = -1;
    for (int i = 0; i < MLF_GPU_MAX_DEVICES; ++i) {
        if (!mlf_gpu_devices[i].active) {
            free_idx = i;
            break;
        }
    }
    if (free_idx < 0) {
        MLF_GPU_UNLOCK();
        return "GPU device handle table full";
    }
    int64_t raw_id = 0;
    const char *err = mlf_gpu_bridge.device_new(flags, &raw_id);
    if (err && *err) {
        MLF_GPU_UNLOCK();
        return err;
    }
    uint32_t gen = mlf_gpu_next_gen++;
    if (mlf_gpu_next_gen > 0x7FFFFFu) mlf_gpu_next_gen = 1;
    mlf_gpu_devices[free_idx].active = 1;
    mlf_gpu_devices[free_idx].generation = gen;
    mlf_gpu_devices[free_idx].raw_id = raw_id;
    *out_handle = (int64_t)(((uint64_t)gen << 8) | (uint64_t)(uint32_t)free_idx);
    MLF_GPU_UNLOCK();
    return "";
}

MLF_GPU_API const char *mlf_gpu_buffer(
    int64_t dev_token, int64_t slot_and_flags,
    unsigned char *bytes, size_t array_len,
    int64_t offset, int64_t byte_len, int64_t *out_slot) {
    *out_slot = 0;
    MLF_GPU_LOCK();
    MlfGpuDevSlot *dev = mlf_gpu_resolve_device_unlocked(dev_token);
    if (!dev || !mlf_gpu_bridge.available) {
        MLF_GPU_UNLOCK();
        return "invalid or closed GPU device handle";
    }
    const char *err = mlf_gpu_bridge.buffer_op(
        dev->raw_id, slot_and_flags, bytes, array_len, offset, byte_len, out_slot);
    MLF_GPU_UNLOCK();
    return err ? err : "";
}

MLF_GPU_API const char *mlf_gpu_texture(
    int64_t dev_token, int64_t slot,
    int64_t width, int64_t height, int64_t depth, int64_t pixel_format,
    const unsigned char *bytes, size_t array_len, int64_t offset,
    int64_t *out_slot) {
    *out_slot = 0;
    MLF_GPU_LOCK();
    MlfGpuDevSlot *dev = mlf_gpu_resolve_device_unlocked(dev_token);
    if (!dev || !mlf_gpu_bridge.available) {
        MLF_GPU_UNLOCK();
        return "invalid or closed GPU device handle";
    }
    const char *err = mlf_gpu_bridge.texture_op(
        dev->raw_id, slot, width, height, depth, pixel_format, bytes, array_len, offset, out_slot);
    MLF_GPU_UNLOCK();
    return err ? err : "";
}

MLF_GPU_API const char *mlf_gpu_pipeline(
    int64_t dev_token,
    const char *msl_src, size_t msl_len,
    const char *entry_name, size_t entry_len,
    int64_t *out_slot) {
    *out_slot = 0;
    MLF_GPU_LOCK();
    MlfGpuDevSlot *dev = mlf_gpu_resolve_device_unlocked(dev_token);
    if (!dev || !mlf_gpu_bridge.available) {
        MLF_GPU_UNLOCK();
        return "invalid or closed GPU device handle";
    }
    const char *err = mlf_gpu_bridge.pipeline_op(
        dev->raw_id, msl_src, msl_len, entry_name, entry_len, out_slot);
    MLF_GPU_UNLOCK();
    return err ? err : "";
}

MLF_GPU_API const char *mlf_gpu_submit_graph(
    int64_t dev_token,
    const unsigned char *cmd_bytes, size_t array_len, int64_t cmd_len,
    double *out_gpu_ms) {
    *out_gpu_ms = 0.0;
    MLF_GPU_LOCK();
    MlfGpuDevSlot *dev = mlf_gpu_resolve_device_unlocked(dev_token);
    if (!dev || !mlf_gpu_bridge.available) {
        MLF_GPU_UNLOCK();
        return "invalid or closed GPU device handle";
    }
    const char *err = mlf_gpu_bridge.submit_graph(
        dev->raw_id, cmd_bytes, array_len, cmd_len, out_gpu_ms);
    MLF_GPU_UNLOCK();
    return err ? err : "";
}

MLF_GPU_API const char *mlf_gpu_release(int64_t dev_token, int64_t target) {
    MLF_GPU_LOCK();
    MlfGpuDevSlot *dev = mlf_gpu_resolve_device_unlocked(dev_token);
    if (!dev || !mlf_gpu_bridge.available) {
        MLF_GPU_UNLOCK();
        return "invalid or closed GPU device handle";
    }
    int64_t raw_id = dev->raw_id;
    if (target == 0) {
        dev->active = 0;
        dev->raw_id = 0;
    }
    const char *err = mlf_gpu_bridge.release_op(raw_id, target);
    MLF_GPU_UNLOCK();
    return err ? err : "";
}

MLF_GPU_API const char *mlf_gpu_decode_image_rgba(
    const unsigned char *enc_bytes, size_t array_len,
    int64_t offset, int64_t byte_len, int64_t target_format,
    int64_t *out_w, int64_t *out_h,
    unsigned char **out_pixels, size_t *out_pixel_bytes) {
    *out_w = 0;
    *out_h = 0;
    *out_pixels = NULL;
    *out_pixel_bytes = 0;
    MLF_GPU_LOCK();
    if (!mlf_gpu_load_bridge_unlocked()) {
        const char *err = mlf_gpu_bridge.load_error;
        MLF_GPU_UNLOCK();
        return err;
    }
    const char *err = mlf_gpu_bridge.decode_image(
        enc_bytes, array_len, offset, byte_len, target_format,
        out_w, out_h, out_pixels, out_pixel_bytes);
    MLF_GPU_UNLOCK();
    return err ? err : "";
}

#endif
