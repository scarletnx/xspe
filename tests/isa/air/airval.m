/* SPDX-License-Identifier: GPL-3.0-or-later */
/* airval.m - load the emitted MTLB modules, check their entry-point types and compile each into a pipeline.
 * newLibraryWithData alone does not reach the GPU's compiler: an unknown intrinsic, a wrong signature or a
 * stage interface that does not match fails first when a pipeline is made. */
#import "airlib.h"
#include <stdio.h>
#include <string.h>

static int function_type(const char *name, MTLFunctionType *out) {
    if (strcmp(name, "vertex") == 0) { *out = MTLFunctionTypeVertex; return 1; }
    if (strcmp(name, "fragment") == 0) { *out = MTLFunctionTypeFragment; return 1; }
    if (strcmp(name, "kernel") == 0) { *out = MTLFunctionTypeKernel; return 1; }
    return 0;
}

/* the other half of a pipeline: a vertex stage with every varying a fragment stage may read, and a fragment stage */
static NSString *partner_source(void) {
    NSMutableString *s = [NSMutableString stringWithString:
        @"#include <metal_stdlib>\nusing namespace metal;\nstruct V { float4 p [[position]];\n"];
    int i;
    for (i = 0; i < 16; i++)
        [s appendFormat:@"float4 v%d [[user(locn%d)]];\n", i, i];
    [s appendString:@"};\nvertex V partner_vs(uint id [[vertex_id]]) { V o; o.p = float4(float(id), 0, 0, 1);\n"];
    for (i = 0; i < 16; i++)
        [s appendFormat:@"o.v%d = float4(float(id));\n", i];
    [s appendString:@"return o; }\nfragment float4 partner_fs() { return float4(1); }\n"];
    return s;
}

static int make_pipeline(id<MTLDevice> dev, id<MTLLibrary> partner, id<MTLFunction> f, const char *mod) {
    NSError *err = nil;
    id p = nil;
    if (f.functionType == MTLFunctionTypeKernel) {
        p = [dev newComputePipelineStateWithFunction:f error:&err];
    } else {
        MTLRenderPipelineDescriptor *d = [[MTLRenderPipelineDescriptor alloc] init];
        int vertex = f.functionType == MTLFunctionTypeVertex;
        id<MTLFunction> other = [partner newFunctionWithName:vertex ? @"partner_fs" : @"partner_vs"];
        d.vertexFunction = vertex ? f : other;
        d.fragmentFunction = vertex ? other : f;
        for (int i = 0; i < 4; i++)
            d.colorAttachments[i].pixelFormat = MTLPixelFormatRGBA32Float;
        d.depthAttachmentPixelFormat = MTLPixelFormatDepth32Float;
        if (vertex) {
            /* every attribute a stage may read: one it does not read is ignored */
            MTLVertexDescriptor *v = [MTLVertexDescriptor vertexDescriptor];
            for (NSUInteger i = 0; i < 16; i++) {
                v.attributes[i].format = MTLVertexFormatFloat4;
                v.attributes[i].bufferIndex = 30;
                v.attributes[i].offset = 16 * i;
            }
            v.layouts[30].stride = 16 * 16;
            d.vertexDescriptor = v;
        }
        p = [dev newRenderPipelineStateWithDescriptor:d error:&err];
        [other release];
        [d release];
    }
    if (!p) {
        fprintf(stderr, "module %s: no pipeline: %s\n", mod, err.localizedDescription.UTF8String);
        return 0;
    }
    [p release];
    return 1;
}

int main(int argc, const char **argv) {
    if (argc < 3) {
        fprintf(stderr, "usage: air_val <out_dir> <module>=<function>=<type>...\n");
        return 2;
    }
    NSString *dir = [NSString stringWithUTF8String:argv[1]];
    id<MTLDevice> dev = MTLCreateSystemDefaultDevice();
    if (!dev) {
        printf("SKIP: no Metal device\n");
        return 77;
    }
    int ok = 1;
    int loaded = 0;
    NSError *perr = nil;
    id<MTLLibrary> partner = [dev newLibraryWithSource:partner_source() options:nil error:&perr];
    if (!partner) {
        fprintf(stderr, "partner stages: %s\n", perr.localizedDescription.UTF8String);
        [dev release];
        return 1;
    }
    for (int i = 2; i < argc; i++) {
        const char *spec = argv[i];
        const char *eq1 = strchr(spec, '=');
        const char *eq2 = eq1 ? strchr(eq1 + 1, '=') : NULL;
        if (!eq1 || !eq2 || eq1 == spec || eq2 == eq1 + 1 || eq2[1] == '\0' || strchr(eq2 + 1, '=')) {
            fprintf(stderr, "bad module spec: %s\n", spec);
            ok = 0;
            continue;
        }
        MTLFunctionType want = 0;
        if (!function_type(eq2 + 1, &want)) {
            fprintf(stderr, "bad function type in %s\n", spec);
            ok = 0;
            continue;
        }
        NSString *mod = [[NSString alloc] initWithBytes:spec length:(NSUInteger)(eq1 - spec)
                                                encoding:NSUTF8StringEncoding];
        NSString *fn = [[NSString alloc] initWithBytes:eq1 + 1 length:(NSUInteger)(eq2 - eq1 - 1)
                                               encoding:NSUTF8StringEncoding];
        NSString *path = [dir stringByAppendingPathComponent:[mod stringByAppendingString:@".metallib"]];
        id<MTLLibrary> lib = load_lib(dev, path);
        if (!lib) {
            [mod release]; [fn release];
            ok = 0;
            continue;
        }
        id<MTLFunction> f = [lib newFunctionWithName:fn];
        if (!f || f.functionType != want) {
            fprintf(stderr, "module %s: function %s missing or wrong type\n",
                    mod.UTF8String, fn.UTF8String);
            ok = 0;
        } else if (!make_pipeline(dev, partner, f, mod.UTF8String)) {
            ok = 0;
        } else {
            loaded++;
        }
        [f release];
        [lib release];
        [mod release];
        [fn release];
    }
    [partner release];
    [dev release];
    if (ok) {
        printf("air val ok: %d modules loaded, a pipeline each\n", loaded);
        return 0;
    }
    return 1;
}
