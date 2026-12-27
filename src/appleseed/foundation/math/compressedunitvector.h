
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

#pragma once

// appleseed.foundation headers.
#include "foundation/math/scalar.h"
#include "foundation/math/vector.h"
#include "foundation/platform/compiler.h"
#ifdef APPLESEED_USE_SSE
#include "foundation/platform/sse.h"
#endif

// Standard headers.
#include <algorithm>
#include <cmath>
#include <cstdint>

namespace foundation
{

//
// The CompressedUnitVector class stores unit vectors
// encoded as 32-bit octahedral unit vectors.
//
// Reference:
//
//   A Survey of Efficient Representations for Independent Unit Vectors.
//   http://jcgt.org/published/0003/02/01/paper-lowres.pdf
//

class CompressedUnitVector
{
  public:
    typedef std::int16_t ValueType;

    // Constructors.
#if APPLESEED_COMPILER_CXX_DEFAULTED_FUNCTIONS
    CompressedUnitVector() = default;     // leave uninitialized
#else
    CompressedUnitVector() {}             // leave uninitialized
#endif

    explicit CompressedUnitVector(const Vector3f& vec);

    operator Vector3f() const;

    bool operator==(const CompressedUnitVector& rhs) const;
    bool operator!=(const CompressedUnitVector& rhs) const;

  private:
    static float sign_not_zero(const float v);
    static ValueType round16(const float f);
    static ValueType floor16(const float f);
    static Vector3f oct_decode(const ValueType bits[2]);

    ValueType m_bits[2];
};


//
// CompressedUnitVector class implementation.
//

inline CompressedUnitVector::CompressedUnitVector(const Vector3f& vec)
{
    ValueType projected[2];

    const float inv_l1_norm = 1.0f / (std::abs(vec[0]) + std::abs(vec[1]) + std::abs(vec[2]));

    if (vec[2] <= 0.0f)
    {
        projected[0] = floor16((1.0f - std::abs(vec[1] * inv_l1_norm)) * sign_not_zero(vec[0]));
        projected[1] = floor16((1.0f - std::abs(vec[0] * inv_l1_norm)) * sign_not_zero(vec[1]));
    }
    else
    {
        projected[0] = floor16(vec[0] * inv_l1_norm);
        projected[1] = floor16(vec[1] * inv_l1_norm);
    }

#ifdef APPLESEED_USE_SSE

    // Decode the four neighbors (i, j) = (0, 0), (0, 1), (1, 0), (1, 1) at once,
    // with the same operations as oct_decode().
    const __m128 zero = _mm_setzero_ps();
    const __m128 one = _mm_set1_ps(1.0f);
    const __m128 sign_mask = _mm_set1_ps(-0.0f);

    // Neighbor coordinates wrap around like ValueType.
    const __m128i bits_x =
        _mm_srai_epi32(_mm_slli_epi32(_mm_add_epi32(_mm_set1_epi32(projected[0]), _mm_setr_epi32(0, 0, 1, 1)), 16), 16);
    const __m128i bits_y =
        _mm_srai_epi32(_mm_slli_epi32(_mm_add_epi32(_mm_set1_epi32(projected[1]), _mm_setr_epi32(0, 1, 0, 1)), 16), 16);

    // Only -32768 maps outside [-1, 1] because 32767 * (1.0f / 32767.0f) == 1.0f.
    const __m128 rcp_32767 = _mm_set1_ps(1.0f / 32767.0f);
    const __m128 x = _mm_max_ps(_mm_mul_ps(_mm_cvtepi32_ps(bits_x), rcp_32767), _mm_set1_ps(-1.0f));
    const __m128 y = _mm_max_ps(_mm_mul_ps(_mm_cvtepi32_ps(bits_y), rcp_32767), _mm_set1_ps(-1.0f));
    const __m128 abs_x = _mm_andnot_ps(sign_mask, x);
    const __m128 abs_y = _mm_andnot_ps(sign_mask, y);
    const __m128 z = _mm_sub_ps(one, _mm_add_ps(abs_x, abs_y));

    const __m128 folded_x = _mm_xor_ps(_mm_sub_ps(one, abs_y), _mm_and_ps(_mm_cmplt_ps(x, zero), sign_mask));
    const __m128 folded_y = _mm_xor_ps(_mm_sub_ps(one, abs_x), _mm_and_ps(_mm_cmplt_ps(y, zero), sign_mask));
    const __m128 folded = _mm_cmplt_ps(z, zero);
    const __m128 dx = _mm_or_ps(_mm_and_ps(folded, folded_x), _mm_andnot_ps(folded, x));
    const __m128 dy = _mm_or_ps(_mm_and_ps(folded, folded_y), _mm_andnot_ps(folded, y));

    const __m128 square_norm = _mm_add_ps(_mm_add_ps(_mm_mul_ps(dx, dx), _mm_mul_ps(dy, dy)), _mm_mul_ps(z, z));
    const __m128 rcp_norm = _mm_div_ps(one, _mm_sqrt_ps(square_norm));

    const __m128 dot_xy =
        _mm_add_ps(
            _mm_mul_ps(_mm_set1_ps(vec[0]), _mm_mul_ps(dx, rcp_norm)),
            _mm_mul_ps(_mm_set1_ps(vec[1]), _mm_mul_ps(dy, rcp_norm)));
    const __m128 dots = _mm_add_ps(dot_xy, _mm_mul_ps(_mm_set1_ps(vec[2]), _mm_mul_ps(z, rcp_norm)));

    // Keep the first neighbor with the largest absolute dot product, or (0, 0) if none is positive.
    const __m128 abs_dots = _mm_andnot_ps(sign_mask, dots);
    const __m128 positive = _mm_cmpgt_ps(abs_dots, zero);
    __m128 error = _mm_and_ps(positive, abs_dots);
    __m128i best =
        _mm_and_si128(
            _mm_castps_si128(positive),
            _mm_or_si128(_mm_and_si128(bits_x, _mm_set1_epi32(0xFFFF)), _mm_slli_epi32(bits_y, 16)));

    const __m128 other_error = _mm_shuffle_ps(error, error, _MM_SHUFFLE(2, 3, 0, 1));
    const __m128i other_best = _mm_shuffle_epi32(best, _MM_SHUFFLE(2, 3, 0, 1));
    const __m128i other_wins = _mm_castps_si128(_mm_cmpgt_ps(other_error, error));
    error = _mm_max_ps(other_error, error);
    best = _mm_or_si128(_mm_and_si128(other_wins, other_best), _mm_andnot_si128(other_wins, best));

    const __m128i last_wins = _mm_castps_si128(_mm_cmpgt_ps(_mm_movehl_ps(error, error), error));
    best =
        _mm_or_si128(
            _mm_and_si128(last_wins, _mm_shuffle_epi32(best, _MM_SHUFFLE(3, 2, 3, 2))),
            _mm_andnot_si128(last_wins, best));

    const std::uint32_t packed = static_cast<std::uint32_t>(_mm_cvtsi128_si32(best));
    m_bits[0] = static_cast<ValueType>(packed & 0xFFFF);
    m_bits[1] = static_cast<ValueType>(packed >> 16);

#else

    ValueType best_projected[2] = {0, 0};
    float error = 0.0f;

    unsigned int bits_x = static_cast<unsigned int>(projected[0]);
    unsigned int bits_y = static_cast<unsigned int>(projected[1]);

    for (unsigned int i = 0; i < 2; ++i)
    {
        for (unsigned int j = 0; j < 2; ++j)
        {
            projected[0] = static_cast<ValueType>(bits_x + i);
            projected[1] = static_cast<ValueType>(bits_y + j);

            const Vector3f decoded = oct_decode(projected);

            const float alt_error = std::abs(dot(vec, decoded));
            if (alt_error > error)
            {
                error = alt_error;
                best_projected[0] = projected[0];
                best_projected[1] = projected[1];
            }
        }
    }

    m_bits[0] = best_projected[0];
    m_bits[1] = best_projected[1];

#endif
}

inline CompressedUnitVector::operator Vector3f() const
{
    return oct_decode(m_bits);
}

inline bool CompressedUnitVector::operator==(const CompressedUnitVector& rhs) const
{
    return m_bits[0] == rhs.m_bits[0] && m_bits[1] == rhs.m_bits[1];
}

inline bool CompressedUnitVector::operator!=(const CompressedUnitVector& rhs) const
{
    return !(*this == rhs);
}

inline float CompressedUnitVector::sign_not_zero(const float v)
{
    return v < 0.0f ? -1.0f : 1.0f;
}

inline CompressedUnitVector::ValueType CompressedUnitVector::round16(const float f)
{
    return round<ValueType>(clamp(f, -1.0f, 1.0f) * 32767.0f);
}

inline CompressedUnitVector::ValueType CompressedUnitVector::floor16(const float f)
{
    return static_cast<ValueType>(std::floor(clamp(f, -1.0f, 1.0f) * 32767.0f));
}

inline Vector3f CompressedUnitVector::oct_decode(const ValueType bits[2])
{
    // Only -32768 maps outside [-1, 1] because 32767 * (1.0f / 32767.0f) == 1.0f.
    const float Rcp32767 = 1.0f / 32767.0f;
    const float x = std::max(bits[0] * Rcp32767, -1.0f);
    const float y = std::max(bits[1] * Rcp32767, -1.0f);
    const float abs_x = std::abs(x);
    const float abs_y = std::abs(y);
    const float z = 1.0f - (abs_x + abs_y);

    // Compute both hemispheres and select, so that loops over arrays can be vectorized.
    const float folded_x = (1.0f - abs_y) * sign_not_zero(x);
    const float folded_y = (1.0f - abs_x) * sign_not_zero(y);
    const bool folded = z < 0.0f;

    return normalize(Vector3f(folded ? folded_x : x, folded ? folded_y : y, z));
}

}       // namespace foundation
