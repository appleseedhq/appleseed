
//
// This source file is part of appleseed.
// Visit https://appleseedhq.net/ for additional information and resources.
//
// This software is released under the MIT license.
//
// Copyright (c) 2018 Esteban Tovagliari, The appleseedhq Organization
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in
// all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
// THE SOFTWARE.
//

// appleseed.foundation headers.
#include "foundation/math/compressedunitvector.h"
#include "foundation/math/rng/distribution.h"
#include "foundation/math/rng/xoroshiro128plus.h"
#include "foundation/math/sampling/mappings.h"
#include "foundation/math/vector.h"
#include "foundation/utility/iostreamop.h"
#include "foundation/utility/test.h"

// Standard headers.
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <limits>

using namespace foundation;

namespace
{
    typedef CompressedUnitVector::ValueType BitsType;

    float ref_sign_not_zero(const float v)
    {
        return v < 0.0f ? -1.0f : 1.0f;
    }

    BitsType ref_floor16(const float f)
    {
        return static_cast<BitsType>(std::floor(clamp(f, -1.0f, 1.0f) * 32767.0f));
    }

    Vector3f ref_oct_decode(const BitsType bits[2])
    {
        Vector3f vec;
        const float Rcp32767 = 1.0f / 32767.0f;
        vec[0] = clamp(bits[0] * Rcp32767, -1.0f, 1.0f);
        vec[1] = clamp(bits[1] * Rcp32767, -1.0f, 1.0f);
        vec[2] = 1.0f - (std::abs(vec[0]) + std::abs(vec[1]));

        if (vec[2] < 0.0f)
        {
            const float tmp = vec[0];
            vec[0] = (1.0f - std::abs(vec[1])) * ref_sign_not_zero(tmp);
            vec[1] = (1.0f - std::abs(tmp)) * ref_sign_not_zero(vec[1]);
        }

        return normalize(vec);
    }

    void ref_oct_encode(const Vector3f& vec, BitsType out_bits[2])
    {
        BitsType projected[2];

        const float inv_l1_norm = 1.0f / (std::abs(vec[0]) + std::abs(vec[1]) + std::abs(vec[2]));

        if (vec[2] <= 0.0f)
        {
            projected[0] = ref_floor16((1.0f - std::abs(vec[1] * inv_l1_norm)) * ref_sign_not_zero(vec[0]));
            projected[1] = ref_floor16((1.0f - std::abs(vec[0] * inv_l1_norm)) * ref_sign_not_zero(vec[1]));
        }
        else
        {
            projected[0] = ref_floor16(vec[0] * inv_l1_norm);
            projected[1] = ref_floor16(vec[1] * inv_l1_norm);
        }

        BitsType best_projected[2] = {0, 0};
        float error = 0.0f;

        const unsigned int bits_x = static_cast<unsigned int>(projected[0]);
        const unsigned int bits_y = static_cast<unsigned int>(projected[1]);

        for (unsigned int i = 0; i < 2; ++i)
        {
            for (unsigned int j = 0; j < 2; ++j)
            {
                projected[0] = static_cast<BitsType>(bits_x + i);
                projected[1] = static_cast<BitsType>(bits_y + j);

                const Vector3f decoded = ref_oct_decode(projected);

                const float alt_error = std::abs(dot(vec, decoded));
                if (alt_error > error)
                {
                    error = alt_error;
                    best_projected[0] = projected[0];
                    best_projected[1] = projected[1];
                }
            }
        }

        out_bits[0] = best_projected[0];
        out_bits[1] = best_projected[1];
    }

    CompressedUnitVector make_from_bits(const BitsType bx, const BitsType by)
    {
        static_assert(sizeof(CompressedUnitVector) == 2 * sizeof(BitsType), "Unexpected CompressedUnitVector size");
        const BitsType bits[2] = { bx, by };
        CompressedUnitVector c;
        std::memcpy(static_cast<void*>(&c), bits, sizeof(bits));
        return c;
    }

    void extract_bits(const CompressedUnitVector& c, BitsType out_bits[2])
    {
        std::memcpy(out_bits, static_cast<const void*>(&c), sizeof(BitsType) * 2);
    }

    bool float_bits_equal(const float a, const float b)
    {
        std::uint32_t ua = 0;
        std::uint32_t ub = 0;
        std::memcpy(&ua, &a, sizeof(ua));
        std::memcpy(&ub, &b, sizeof(ub));
        return ua == ub;
    }
}

TEST_SUITE(Foundation_Math_CompressedUnitVector)
{
    TEST_CASE(RoundTrip)
    {
        const size_t N = 2048;
        Xoroshiro128plus rng(349, 684658);

        for (size_t i = 0; i < N; ++i)
        {
            const Vector2f s(rand_float1(rng), rand_float1(rng));
            const Vector3f v = sample_sphere_uniform(s);

            const CompressedUnitVector compressed_v(v);
            const Vector3f uncompressed_v(compressed_v);

            const float cos_vv = dot(v, uncompressed_v);
            EXPECT_FEQ_EPS(1.0f, cos_vv, 1.0e-6f);
        }
    }

    TEST_CASE(EncodeMatchesScalarReferenceOnAxesTiesAndBoundaries)
    {
        const Vector3f vectors[] =
        {
            Vector3f(1.0f, 0.0f, 0.0f),
            Vector3f(-1.0f, 0.0f, 0.0f),
            Vector3f(0.0f, 1.0f, 0.0f),
            Vector3f(0.0f, -1.0f, 0.0f),
            Vector3f(0.0f, 0.0f, 1.0f),
            Vector3f(0.0f, 0.0f, -1.0f),
            Vector3f(-0.0f, 0.0f, 1.0f),
            Vector3f(0.0f, -0.0f, -1.0f),
            Vector3f(1.0f, -0.0f, -0.0f),
            Vector3f(-0.0f, 1.0f, -0.0f),
            normalize(Vector3f(1.0f, 1.0f, 1.0f)),
            normalize(Vector3f(-1.0f, 1.0f, 1.0f)),
            normalize(Vector3f(1.0f, -1.0f, 1.0f)),
            normalize(Vector3f(-1.0f, -1.0f, 1.0f)),
            normalize(Vector3f(1.0f, 1.0f, -1.0f)),
            normalize(Vector3f(-1.0f, 1.0f, -1.0f)),
            normalize(Vector3f(1.0f, -1.0f, -1.0f)),
            normalize(Vector3f(-1.0f, -1.0f, -1.0f)),
            normalize(Vector3f(1.0f, 0.0f, -0.5f)),
            normalize(Vector3f(0.0f, 1.0f, -0.5f)),
            normalize(Vector3f(-1.0f, 0.0f, -0.5f)),
            normalize(Vector3f(0.0f, -1.0f, -0.5f)),
            normalize(Vector3f(1.0f, 1.0e-7f, 0.0f)),
            normalize(Vector3f(1.0f, -1.0e-7f, 0.0f)),
            normalize(Vector3f(1.0f, 0.0f, 1.0e-7f)),
            normalize(Vector3f(1.0f, 0.0f, -1.0e-7f)),
            normalize(Vector3f(1.0f, -1.0e-8f, 1.0e-8f)),
            normalize(Vector3f(1.0e-7f, 1.0e-7f, -1.0f)),
            normalize(Vector3f(-1.0e-7f, -1.0e-7f, -1.0f)),
            normalize(Vector3f(0.5f, 0.5f, 0.0f)),
            normalize(Vector3f(-0.5f, 0.5f, 0.0f)),
            normalize(Vector3f(0.5f, -0.5f, 0.0f)),
            normalize(Vector3f(-0.5f, -0.5f, 0.0f)),
            // Negative-z near-axis seams where projected[0] or projected[1] hits 32767
            // and the neighbor offset +1 wraps as int16_t to -32768.
            Vector3f(0.113111608f, -2.90947211e-10f, -0.993582249f),
            Vector3f(-2.90947211e-10f, 0.113111608f, -0.993582249f)
        };

        for (size_t i = 0; i < sizeof(vectors) / sizeof(vectors[0]); ++i)
        {
            const CompressedUnitVector c(vectors[i]);
            BitsType got[2];
            BitsType expected[2];
            extract_bits(c, got);
            ref_oct_encode(vectors[i], expected);

            EXPECT_EQ(expected[0], got[0]);
            EXPECT_EQ(expected[1], got[1]);
        }

        // Sweep random unit, near-axis (exercising 32767 + 1 wrap), and scaled inputs.
        Xoroshiro128plus rng(349, 684658);
        for (size_t i = 0; i < 4096; ++i)
        {
            const Vector2f s(rand_float1(rng), rand_float1(rng));
            const Vector3f v = sample_sphere_uniform(s);
            Vector3f near_axis = v;
            near_axis[i % 3] *= 1.0e-5f * rand_float1(rng);
            if (i & 8)
                near_axis[(i + 1) % 3] *= 1.0e-6f;
            const Vector3f samples[3] =
            {
                v,
                normalize(near_axis),
                v * (rand_float1(rng) * 100.0f)
            };

            for (size_t k = 0; k < 3; ++k)
            {
                const CompressedUnitVector c(samples[k]);
                BitsType got[2];
                BitsType expected[2];
                extract_bits(c, got);
                ref_oct_encode(samples[k], expected);

                EXPECT_EQ(expected[0], got[0]);
                EXPECT_EQ(expected[1], got[1]);
            }
        }
    }

    TEST_CASE(EncodeSpecialInputsRespectPositiveDotGate)
    {
        const float dmin = std::numeric_limits<float>::denorm_min();
        const Vector3f specials[] =
        {
            // Subnormal x, y with z == 0: inv_l1_norm overflows to +inf, clamping
            // projected to (-32767, -32767), where all 4 candidates have |dx|, |dy| < 1e-4
            // so dot(vec, decoded) == 0.0f for every candidate and the positive-dot gate
            // must return (0, 0) rather than (-32767, -32767).
            Vector3f(dmin, dmin, 0.0f),
            Vector3f(-dmin, dmin, 0.0f),
            Vector3f(dmin, -dmin, 0.0f),
            Vector3f(-dmin, -dmin, 0.0f),
            Vector3f(3.0e38f, 3.0e38f, 3.0e38f),
            Vector3f(-3.0e38f, 3.0e38f, -3.0e38f),
            Vector3f(1.0e-38f, 3.0e38f, -3.0e38f),
            Vector3f(3.0e38f, 1.0e-38f, -3.0e38f),
            Vector3f(1.0e-38f, 1.0e-38f, -1.0e-38f),
            Vector3f(1.0000001f, -0.99999994f, -1.0e-38f)
        };

        for (size_t i = 0; i < sizeof(specials) / sizeof(specials[0]); ++i)
        {
            const CompressedUnitVector c(specials[i]);
            BitsType got[2];
            BitsType expected[2];
            extract_bits(c, got);
            ref_oct_encode(specials[i], expected);

            EXPECT_EQ(expected[0], got[0]);
            EXPECT_EQ(expected[1], got[1]);
        }

        // Explicitly confirm the all-zero-dot case resolves to (0, 0).
        BitsType zero_dot_bits[2];
        extract_bits(CompressedUnitVector(Vector3f(dmin, dmin, 0.0f)), zero_dot_bits);
        EXPECT_EQ(static_cast<BitsType>(0), zero_dot_bits[0]);
        EXPECT_EQ(static_cast<BitsType>(0), zero_dot_bits[1]);
    }

    TEST_CASE(DecodeMatchesScalarReferenceAtClampAndFoldBoundaries)
    {
        const BitsType pairs[][2] =
        {
            { 0, 0 },
            { 32767, 0 },
            { -32767, 0 },
            { -32768, 0 },
            { 0, 32767 },
            { 0, -32767 },
            { 0, -32768 },
            { -32768, -32768 },
            { -32768, 32767 },
            { 32767, -32768 },
            { 32767, 32767 },
            { -32766, 1 },
            { -32766, -1 },
            { 1, -32766 },
            { 32766, 1 },
            { 16384, 16383 },
            { 16383, 16384 },
            { -16384, 16383 },
            { 16384, -16383 },
            { -16384, -16383 },
            { 16384, 16384 },
            { 25000, 15000 },
            { -25000, 15000 },
            { 25000, -15000 },
            { -25000, -15000 },
            { 12000, 28000 },
            { -12000, 28000 },
            { 12000, -28000 },
            { -12000, -28000 }
        };

        for (size_t i = 0; i < sizeof(pairs) / sizeof(pairs[0]); ++i)
        {
            const CompressedUnitVector c = make_from_bits(pairs[i][0], pairs[i][1]);
            const Vector3f got(c);
            const Vector3f expected = ref_oct_decode(pairs[i]);

            EXPECT_TRUE(float_bits_equal(expected[0], got[0]));
            EXPECT_TRUE(float_bits_equal(expected[1], got[1]));
            EXPECT_TRUE(float_bits_equal(expected[2], got[2]));
        }
    }
}
