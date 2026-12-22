// Example kernels for the OpenCL C lexer.

#define TILE 16

constant float weights[3] = {0.25f, 0.5f, 0.25f};

/* Scales a vector by a factor. */
__kernel void scale(__global const float *in, __global float *out,
                    const float factor)
{
    size_t i = get_global_id(0);
    out[i] = in[i] * factor;
}

kernel void blur(read_only image2d_t src, write_only image2d_t dst,
                 sampler_t sampler)
{
    int2 pos = (int2)(get_global_id(0), get_global_id(1));
    float4 sum = (float4)(0.0f);
    for (int d = -1; d <= 1; d++) {
        sum += weights[d + 1] * read_imagef(src, sampler, pos + (int2)(d, 0));
    }
    write_imagef(dst, pos, sum);
}

__kernel __attribute__((reqd_work_group_size(TILE, 1, 1)))
void reduce(__global const uint *in, __global uint *out, __local uint *tmp)
{
    uint lid = get_local_id(0);
    tmp[lid] = in[get_global_id(0)];
    barrier(CLK_LOCAL_MEM_FENCE);
    for (uint s = get_local_size(0) / 2; s > 0; s >>= 1) {
        if (lid < s)
            tmp[lid] += tmp[lid + s];
        barrier(CLK_LOCAL_MEM_FENCE);
    }
    if (lid == 0)
        out[get_group_id(0)] = tmp[0];
}

kernel void to_bytes(global const float4 *in, global uchar4 *out)
{
    size_t i = get_global_id(0);
    float4 v = vload4(i, (global const float *)in);
    out[i] = convert_uchar4_sat_rte(v * 255.0f);
    uint bits = as_uint(v.x);
    (void)bits;
}
