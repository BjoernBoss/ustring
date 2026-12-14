/* SPDX-License-Identifier: BSD-3-Clause */
/* Copyright (c) 2024-2026 Bjoern Boss Henrichsen */
#pragma once

#include "../common/str-common.h"
#include "str-numcommon.h"

namespace str {
	namespace detail {
		/* ensure that exponent of this size will not result in any overflows for primitive additions
		*	(including additions/subtractions of normal integer-type sizes such as 32/64/128/...) */
		static constexpr int32_t LargeIntSafeExponentLimit = (0x01 << 24);

		/* type of a single data-package of the large integers and type to hold the product of two data-packages */
		using PackType = uint32_t;
		using WidePackType = uint64_t;
		static constexpr uint32_t PackBits = std::numeric_limits<detail::PackType>::digits;
		static_assert(std::numeric_limits<detail::WidePackType>::digits >= 2 * detail::PackBits, "Wide type must be able to hold the product of two data-packages");
		static_assert(detail::PackBits >= 32, "Data-packages must be able to hold the 32-bit magnitudes of the radices");

		/* precomputed powers of ten are stored as 32-bit data-packages (the small powers as two data-packages each) */
		static_assert(detail::PackBits == 32, "Precomputed powers of ten must be regenerated for the size of the data-packages");
		struct PreComputedEntry {
			uint32_t size = 0;
			uint32_t nulls = 0;
			uint32_t offset = 0;
		};
		static constexpr uint32_t MaxPowerTenEntries = 16;
		static constexpr uint32_t MaxPowerTenSplit = 20;
		static constexpr uint32_t MaxPowerTenExponentDegrade = detail::MaxPowerTenSplit * detail::MaxPowerTenEntries * 4;
		static constexpr detail::PreComputedEntry PreComputedPowerTen[detail::MaxPowerTenEntries] = {
			{ 0x01, 0x00, 0x000 }, { 0x03, 0x00, 0x001 }, { 0x04, 0x01, 0x004 }, { 0x06, 0x01, 0x008 }, { 0x07, 0x02, 0x00e }, { 0x08, 0x03, 0x015 }, { 0x0a, 0x03, 0x01d }, { 0x0b, 0x04, 0x027 },
			{ 0x0c, 0x05, 0x032 }, { 0x0e, 0x05, 0x03e }, { 0x0f, 0x06, 0x04c }, { 0x11, 0x06, 0x05b }, { 0x12, 0x07, 0x06c }, { 0x13, 0x08, 0x07e }, { 0x16, 0x08, 0x091 }, { 0x17, 0x09, 0x0a7 }
		};
		static constexpr detail::PackType PreComputedPowerTenData[] = {
			0x00000001, 0x63100000, 0x6bc75e2d, 0x00000005, 0xb9f56100, 0x5ca4bfab, 0x6329f1c3, 0x0000001d,
			0x10000000, 0x946590d9, 0xd762422c, 0x9a224501, 0x4f272617, 0x0000009f, 0xcec10000, 0x63a22764,
			0xefa418ca, 0xcdd17b25, 0x6bdfef70, 0x9dea3e1f, 0x0000035f, 0xa82e8f10, 0xaab24308, 0x8e211a7c,
			0xf38ace40, 0x84c4ce0b, 0x7ceb0b27, 0xad2594c3, 0x00001249, 0x21000000, 0x17bb8a0c, 0x56af8ea4,
			0x06479fa9, 0x5d4bb236, 0x80dc5fe0, 0xf0feaa0a, 0xa88ed940, 0x6b1a80d0, 0x00006323, 0x1e851000,
			0x6e4f615b, 0x187b2a69, 0x0450e21c, 0x2fdd342b, 0x635027ee, 0xa6c97199, 0x8e4ae916, 0x17082e28,
			0x1a496e6f, 0x0002196e, 0xfbc32d81, 0x5222d0f4, 0xb70f2850, 0x5713f2f3, 0xdc421413, 0xd6395d7d,
			0xf8591999, 0x0092381c, 0x86b314d6, 0x7aa577b9, 0x12b7fe61, 0x000b616a, 0xbb100000, 0x02f79478,
			0x8c1b74c0, 0xb0f05d00, 0xa9dbc675, 0xe2d9b914, 0x650f72df, 0x77284b4c, 0x6df6e016, 0x514391c2,
			0x2795c9cf, 0xd6e2ab55, 0x9ca8e627, 0x003db1a6, 0xb9b2e100, 0x8288753c, 0xcd3f1693, 0x89b43a6b,
			0x089e87de, 0x684d4546, 0xfddba60c, 0xdf249391, 0x3068ec13, 0x99b44427, 0xb68141ee, 0x5802cac3,
			0xd96851f1, 0x7d7625a2, 0x014e718d, 0x10000000, 0x09ab5531, 0xa60c58d2, 0x566126cb, 0x6a1c8387,
			0x7587f4c1, 0x2c44e876, 0x41a047cf, 0xc908059e, 0xa0ba063e, 0xe7cfc8e8, 0xe1fac055, 0xef0144b2,
			0x24207eb0, 0xd1722573, 0xe4b8f981, 0x071505ae, 0x1c410000, 0x6e174a27, 0xec62ae57, 0xef2289aa,
			0xb6a2fbdd, 0x17e1efe4, 0x3366bdf2, 0x37b48880, 0xbfb82c3e, 0x19acde91, 0xd4f46408, 0x35ff6a4e,
			0x67566a0e, 0x40dbb914, 0x782a3bca, 0x6b329b68, 0xf5afc5d9, 0x266469bc, 0x97cbe710, 0x26d769e8,
			0xb4e4723e, 0x5b90aa86, 0x9c333922, 0x4b7a0775, 0x2d47e991, 0x9a6ef977, 0x160b40e7, 0x0c92f8c4,
			0xf25ff010, 0x25c36c11, 0xc9f98b42, 0x730b919d, 0x05ff7caf, 0xb0432d85, 0x2d2b7569, 0xa657842c,
			0xd01fef10, 0xa1000000, 0x6c5cd4e9, 0x9be47d6f, 0xf93bd9e7, 0x77626fa1, 0xc68b3451, 0xde2b59e8,
			0xcf3cde58, 0x2246ff58, 0xa8577c15, 0x26e77559, 0x17776753, 0xebe6b763, 0xe3fd0a5f, 0x33e83969,
			0xa805a035, 0xf631b987, 0x211f0f43, 0xd85a43db, 0xab1bf596, 0x683f19a2, 0x00000004, 0xf4dd1000,
			0x5d450952, 0xaeb442e1, 0xa3b3342e, 0x3fcda36f, 0xb4287a6e, 0x4bc177f7, 0x67d2c8d0, 0xaea8f8e0,
			0xadc93b67, 0x6cc856b3, 0x959d9d0b, 0x5b48c100, 0x4abe8a3d, 0x52d936f4, 0x71dbe84d, 0xf91c21c5,
			0x4a458109, 0xd7aad86a, 0x08e14c7c, 0x759ba59c, 0xe43c8800, 0x00000017
		};
		static constexpr detail::PackType PreComputedPowerTenSmall[detail::MaxPowerTenSplit * 2] = {
			0x00000001, 0x00000000, 0x0000000a, 0x00000000, 0x00000064, 0x00000000, 0x000003e8, 0x00000000,
			0x00002710, 0x00000000, 0x000186a0, 0x00000000, 0x000f4240, 0x00000000, 0x00989680, 0x00000000,
			0x05f5e100, 0x00000000, 0x3b9aca00, 0x00000000, 0x540be400, 0x00000002, 0x4876e800, 0x00000017,
			0xd4a51000, 0x000000e8, 0x4e72a000, 0x00000918, 0x107a4000, 0x00005af3, 0xa4c68000, 0x00038d7e,
			0x6fc10000, 0x002386f2, 0x5d8a0000, 0x01634578, 0xa7640000, 0x0de0b6b3, 0x89e80000, 0x8ac72304
		};

		template <size_t Units>
		static constexpr bool DynamicInt = (Units < 2);

		/* large integer with optional dynamic capacity (Invariant: if size > 0: data[size - 1] must never be null)
		*	- requires at least two units to be static, else dynamic capacity is used
		*	- last data-package is considered scratch-pad and is not guaranteed to preserve any information */
		template <size_t Units>
		struct LargeInt {
			std::conditional_t<detail::DynamicInt<Units>, std::vector<detail::PackType>, detail::PackType[std::max<size_t>(Units, 1)]> data{};
			uint32_t size = 0;
			uint32_t nulls = 0;
			uint32_t capacity = 0;
		};

		template <size_t Units>
		constexpr detail::LargeInt<Units> LargeLoad(uint64_t v, uint32_t capacity) {
			detail::LargeInt<Units> out;
			out.capacity = std::max<uint32_t>(capacity, 2);
			if constexpr (detail::DynamicInt<Units>)
				out.data.resize(out.capacity);
			else
				out.capacity = std::min<uint32_t>(out.capacity, uint32_t(Units));

			/* check if the value itself is null */
			if (v == 0)
				return out;

			/* write the value itself to the output integer, as compressed as possible (value covers at most two data-packages) */
			if ((out.data[0] = detail::PackType(v)))
				out.size = 1;
			else
				out.nulls = 1;
			if constexpr (detail::PackBits < 64) {
				if ((out.data[out.size] = detail::PackType(v >> detail::PackBits)))
					++out.size;
			}
			return out;
		}
		template <size_t Units, size_t SUnits>
		constexpr detail::LargeInt<Units> LargeLoad(const detail::LargeInt<SUnits>& src, uint32_t capacity) {
			detail::LargeInt<Units> out = detail::LargeLoad<Units>(0, capacity);

			/* copy the source data over (lower data-packages are dropped, if they do not fit into the capacity) */
			uint32_t shift = (src.size <= out.capacity ? 0 : src.size - out.capacity);
			std::copy(std::begin(src.data) + shift, std::begin(src.data) + src.size, std::begin(out.data));

			/* update the state itself */
			out.size = src.size - shift;
			out.nulls = src.nulls + shift;
			return out;
		}
		template <size_t Units>
		constexpr void LargeMulAdd(detail::LargeInt<Units>& a, detail::PackType mul, detail::PackType add) {
			/* check if the product is null, in which case only the value to be added remains */
			if (a.size == 0 || mul == 0) {
				a.data[0] = add;
				a.size = (add == 0 ? 0 : 1);
				a.nulls = 0;
				return;
			}

			/* check if the added value needs to be inserted into the null-values of the large integer */
			if (a.size + a.nulls >= a.capacity)
				add = 0;
			else if (add != 0 && a.nulls > 0) {
				for (uint32_t i = a.size; i > 0; --i)
					a.data[i - 1 + a.nulls] = a.data[i - 1];
				for (uint32_t i = 0; i < a.nulls; ++i)
					a.data[i] = 0;
				a.size += a.nulls;
				a.nulls = 0;
			}

			/* check if anything remains to be done */
			if (mul == 1 && add == 0)
				return;

			/* count the leading nulls of a and compute its actual size (leading nulls are required if addition is performed) */
			uint32_t aOff = 0;
			if (add == 0) while (a.data[aOff] == 0)
				++aOff;
			uint32_t aSize = a.size - aOff;

			/* compute the output size and nulls and check if additional information must be skipped, as the result would overflow the capacity */
			a.size = aSize + 1;
			a.nulls += aOff;
			bool skip = (a.size > a.capacity);

			/* perform the actual multiplication into the output (cannot overwrite used data, as it first reads from a, then writes, and aOff can at most be positive) */
			detail::PackType carry = add;
			if (skip) {
				a.size = a.capacity;
				++a.nulls;
				carry = detail::PackType((detail::WidePackType(mul) * a.data[aOff]) >> detail::PackBits);
				++aOff;
				--aSize;
			}

			/* iterate over the elements of a and perform the multiplication */
			for (uint32_t i = 0; i < aSize; ++i) {
				detail::WidePackType value = detail::WidePackType(mul) * a.data[aOff + i] + carry;

				/* write the value to the output and update the shift */
				a.data[i] = detail::PackType(value);
				carry = detail::PackType(value >> detail::PackBits);
			}

			/* write the remainder of the carry to the output */
			a.data[aSize] = carry;

			/* clip any trailing nulls in the output (cannot underflow as value cannot be null) */
			while (a.data[a.size - 1] == 0)
				--a.size;
		}
		template <size_t Units>
		constexpr int LargeScaledCompare(const detail::LargeInt<Units>& a, detail::PackType aScale, const detail::LargeInt<Units>& b, detail::PackType bScale, const detail::LargeInt<Units>& t, detail::PackType tScale) {
			/* compute the range of data-packages covered by the values */
			uint32_t low = std::min<uint32_t>({ a.nulls, b.nulls, t.nulls }), top = std::max<uint32_t>({ a.nulls + a.size, b.nulls + b.size, t.nulls + t.size });

			/* compute sign(a * aScale + b * bScale - t * tScale) by walking over the data
			*	packages, scaling each number individually, and computing the walking sum */
			uint64_t aWalk = 0, bWalk = 0, tWalk = 0;
			int64_t walker = 0;
			detail::PackType dropped = 0;
			for (uint32_t i = low; i < top; ++i) {
				/* compute the scaled values and update the walking result over them */
				if (i - a.nulls < a.size)
					aWalk += uint64_t(a.data[i - a.nulls]) * aScale;
				if (i - b.nulls < b.size)
					bWalk += uint64_t(b.data[i - b.nulls]) * bScale;
				if (i - t.nulls < t.size)
					tWalk += uint64_t(t.data[i - t.nulls]) * tScale;
				walker += int64_t(detail::PackType(aWalk)) + int64_t(detail::PackType(bWalk)) - int64_t(detail::PackType(tWalk));
				aWalk >>= detail::PackBits, bWalk >>= detail::PackBits, tWalk >>= detail::PackBits;

				/* check if the dropped difference was non-null */
				dropped |= detail::PackType(walker);
				walker >>= detail::PackBits;
			}

			/* add the final result together and check if a difference remains, which carries
			*	the sign, and otherwise the value was >= 0 and the dropped bits map to which */
			walker += int64_t(aWalk) + int64_t(bWalk) - int64_t(tWalk);
			if (walker != 0)
				return (walker < 0 ? -1 : 1);
			return (dropped != 0 ? 1 : 0);
		}
		template <size_t Units>
		constexpr detail::LargeInt<Units> LargeMul(const detail::LargeInt<Units>& a, const detail::LargeInt<Units>& b) {
			detail::LargeInt<Units> out = detail::LargeLoad<Units>(0, a.capacity);

			/* check if the values themselves are null */
			if (a.size == 0 || b.size == 0)
				return out;

			/* count the leading nulls of a and b and compute their actual sizes */
			uint32_t aOff = 0, bOff = 0;
			while (a.data[aOff] == 0)
				++aOff;
			while (b.data[bOff] == 0)
				++bOff;
			uint32_t aSize = a.size - aOff, bSize = b.size - bOff;

			/* compute the output size and nulls and check if additional information must be skipped, as the result would overflow the capacity */
			out.size = aSize + bSize;
			out.nulls = a.nulls + b.nulls + aOff + bOff;
			uint32_t skipped = 0;
			if (out.size > out.capacity) {
				skipped = (out.size - out.capacity);
				out.size = out.capacity;
				out.nulls += skipped;
			}

			/* perform the multiplication with the smaller of the two values on the outer loop */
			detail::PackType* resData = &out.data[0];
			const detail::PackType* outerData = (aSize <= bSize ? &a.data[aOff] : &b.data[bOff]);
			const detail::PackType* innerData = (aSize <= bSize ? &b.data[bOff] : &a.data[aOff]);
			uint32_t outerSize = (aSize <= bSize ? aSize : bSize), innerSize = (aSize <= bSize ? bSize : aSize);
			for (uint32_t oIndex = 0; oIndex < outerSize; ++oIndex) {
				detail::WidePackType oValue = outerData[oIndex];

				/* check if any data to be multiplied exist and compute the index into the output buffer and into the input inner-data */
				if (oValue == 0)
					continue;
				uint32_t iIndex = 0;
				detail::PackType carry = 0;
				if (oIndex < skipped) {
					if ((iIndex = skipped - oIndex) >= innerSize)
						continue;
					carry = detail::PackType((oValue * innerData[iIndex - 1]) >> detail::PackBits);
				}

				/* iterate over the elements of a and perform the multiplication */
				for (; iIndex < innerSize; ++iIndex) {
					detail::WidePackType value = oValue * innerData[iIndex] + resData[oIndex + iIndex - skipped] + carry;

					/* write the value to the output and update the shift */
					resData[oIndex + iIndex - skipped] = detail::PackType(value);
					carry = detail::PackType(value >> detail::PackBits);
				}

				/* write the remainder of the carry to the output */
				resData[oIndex + iIndex - skipped] = carry;
			}

			/* clip any trailing nulls in the output (cannot underflow as value cannot be null) */
			while (out.data[out.size - 1] == 0)
				--out.size;
			return out;
		}
		template <size_t Units>
		constexpr detail::PackType LargeDiv(detail::LargeInt<Units>& n, const detail::LargeInt<Units>& d) {
			int32_t diff = int32_t(n.nulls + n.size) - int32_t(d.nulls + d.size);
			if (diff < 0 || n.size == 0)
				return 0;

			/* skip any leading nulls in the denominator (cannot overflow, as the denominator must not be null) */
			uint32_t dOff = 0;
			while (d.data[dOff] == 0)
				++dOff;
			uint32_t dSize = (d.size - dOff);

			/* extract the high-order denominator to be used (shift it for the highest bit of the data-package to be set) */
			uint32_t shift = uint32_t(std::countl_zero(d.data[dOff + dSize - 1]));
			detail::WidePackType denValue = detail::WidePackType(d.data[dOff + dSize - 1]) << shift;
			if (shift != 0 && dSize > 1)
				denValue |= detail::WidePackType(d.data[dOff + dSize - 2] >> (detail::PackBits - shift));

			/* perform the division by performing a partial division (only using the high-order values) and then performing a multiply-subtraction */
			detail::PackType result = 0;
			while (diff >= 0) {
				/* check if the numerator needs to be shifted such that the subtraction has enough space to be performed without
				*	loss of information (cannot result in an underflow of nulls, as total difference must at least be equal) */
				uint32_t minSize = (diff > 0 && dSize < n.capacity ? dSize + 1 : dSize);
				if (minSize > n.size) {
					uint32_t nulls = (minSize - n.size);
					for (uint32_t i = minSize; i > 0; --i)
						n.data[i - 1] = (i > nulls ? n.data[i - 1 - nulls] : 0);
					n.nulls -= nulls;
					n.size += nulls;
				}

				/* extract the next numerator to be used and check if the end has been reached */
				detail::WidePackType numValue = n.data[n.size - 1];
				if (shift != 0) {
					numValue <<= shift;
					if (n.size > 1)
						numValue |= (detail::WidePackType(n.data[n.size - 2]) >> (detail::PackBits - shift));
				}
				if (diff == 0 && numValue < denValue)
					break;

				/* check if the division can be extended by one data-package */
				bool additional = (diff > 0 && numValue <= std::numeric_limits<detail::PackType>::max());
				if (additional) {
					numValue <<= detail::PackBits;
					if (n.size > 1)
						numValue |= detail::WidePackType(n.data[n.size - 2]) << shift;
					if (n.size > 2)
						numValue |= (detail::WidePackType(n.data[n.size - 3]) >> (detail::PackBits - shift));
				}

				/* perform the actual division and limit it to prevent overflows (will at all times result in a value
				*	of at least 1, as any numerator smaller than/equal to denominator will result in additional-data
				*	being passed in, and any other value is already larger and will therefore at least result in 1) */
				detail::WidePackType divResult = numValue / denValue;
				if (divResult > std::numeric_limits<detail::PackType>::max())
					divResult = std::numeric_limits<detail::PackType>::max();

				/* setup the offsets and actual size to be used for the multiply-subtraciton (loss
				*	of information in case of the denominator holding maximum-number of information) */
				detail::PackType borrow = 0, lostSlot = 0;
				uint32_t subSize = dSize;
				int32_t nOff = int32_t(n.size - dSize);
				if (additional) {
					++subSize;
					--nOff;
				}

				/* perform the mulitply-subtraction on the numerator */
				for (uint32_t i = 0; i < subSize; ++i) {
					detail::WidePackType sub = borrow;
					if (i < dSize)
						sub += d.data[dOff + i] * divResult;
					borrow = detail::PackType(sub >> detail::PackBits);

					/* perform the subtraction and check if a borrow has to be carried through */
					if (i > 0 || nOff >= 0) {
						uint32_t index = uint32_t(int32_t(i) + nOff);
						if (n.data[index] < detail::PackType(sub))
							++borrow;
						n.data[index] -= detail::PackType(sub);
					}
					else if (detail::PackType(sub) > 0) {
						lostSlot = detail::PackType(0) - detail::PackType(sub);
						++borrow;
					}
				}

				/* check if a borrow is left, in which case the result was too large and has to be added back again */
				while (borrow > 0) {
					--divResult;

					/* perform the addition back again (any remaining carry is equivalent to the previous borrow, which is now being fixed) */
					detail::PackType carry = 0;
					for (uint32_t i = 0; i < subSize; ++i) {
						detail::WidePackType add = carry;
						if (i < dSize)
							add += d.data[dOff + i];

						if (i == 0 && nOff < 0) {
							add += lostSlot;
							lostSlot = detail::PackType(add);
						}
						else {
							uint32_t index = uint32_t(int32_t(i) + nOff);
							add += n.data[index];
							n.data[index] = detail::PackType(add);
						}
						carry = detail::PackType(add >> detail::PackBits);
					}
					borrow -= carry;
				}

				/* check if the division yielded no result, in which case the numerator holds the remainder (check
				*	before updating the result, as it might contain the valid result from the previous iteration) */
				if (divResult == 0)
					return result;
				result = detail::PackType(divResult);

				/* update the numerator size by checking how many slots have been cleared form the numerator */
				while (n.size > 0 && n.data[n.size - 1] == 0) {
					--n.size;
					--diff;
				}

				/* check if this was a 'perfect-division', in which case the numerator holds no information anymore */
				if (n.size == 0) {
					n.nulls = 0;
					break;
				}
			}
			return result;
		}
		template <size_t Units>
		constexpr detail::LargeInt<Units> LargePowDef(const detail::LargeInt<Units>& v, uint32_t b, uint32_t e) {
			detail::LargeInt<Units> out = v, temp = detail::LargeLoad<Units>(b, v.capacity);

			/* square-multiply algorithm */
			while (e > 0) {
				if (e & 0x01)
					out = detail::LargeMul<Units>(out, temp);
				if ((e >>= 1) > 0)
					temp = detail::LargeMul<Units>(temp, temp);
			}
			return out;
		}
		template <size_t Units>
		constexpr detail::LargeInt<Units> LargePowSmall(const detail::LargeInt<Units>& v, uint32_t b, uint32_t e) {
			detail::LargeInt<Units> out = v;

			/* perform the direct in-place scale-up (using square-multiply algorithm) */
			uint32_t scaleUp = 1, walk = b;
			while (e > 0) {
				if (e & 0x01)
					scaleUp *= walk;
				if ((e >>= 1) > 0)
					walk *= walk;
			}

			/* perform the small multiplication and return the value */
			detail::LargeMulAdd<Units>(out, scaleUp, 0);
			return out;
		}
		template <size_t Units>
		constexpr detail::LargeInt<Units> LargePowTwo(const detail::LargeInt<Units>& v, uint32_t e) {
			detail::LargeInt<Units> out = v;

			/* compute the shift to be applied to the nulls itself and multiply the rest with the remainder */
			out.nulls += (e / detail::PackBits);
			if ((e %= detail::PackBits) > 0)
				detail::LargeMulAdd<Units>(out, detail::PackType(0x01) << e, 0);
			return out;
		}
		template <size_t Units>
		constexpr detail::LargeInt<Units> LargePowTen(const detail::LargeInt<Units>& v, uint32_t e) {
			detail::LargeInt<Units> out = v, temp = detail::LargeLoad<Units>(0, v.capacity);

			do {
				/* break up the power-computation (but limit it by the precomputed amount of data, might require multiple iterations for very large exponents) */
				uint32_t large = std::min<uint32_t>(e / detail::MaxPowerTenSplit, detail::MaxPowerTenEntries - 1), small = (e % detail::MaxPowerTenSplit);

				/* perform the large multiplication */
				if (large > 0) {
					const detail::PreComputedEntry& entry = detail::PreComputedPowerTen[large];

					/* populate the intermediate large-int */
					temp.size = std::min<uint32_t>(temp.capacity, entry.size);
					uint32_t skipped = (entry.size - temp.size);
					temp.nulls = entry.nulls + skipped;
					std::copy(detail::PreComputedPowerTenData + entry.offset + skipped, detail::PreComputedPowerTenData + entry.offset + skipped + temp.size, std::begin(temp.data));

					/* perform the multiplication */
					out = detail::LargeMul<Units>(out, temp);
					e -= large * detail::MaxPowerTenSplit;
				}

				/* perform the small multiplication */
				if (small > 0) {
					/* populate the intermediate large-int */
					temp.nulls = 0;
					temp.size = 2;
					std::copy(detail::PreComputedPowerTenSmall + small * 2, detail::PreComputedPowerTenSmall + small * 2 + temp.size, std::begin(temp.data));
					if (temp.data[1] == 0)
						--temp.size;

					/* perform the multiplication */
					out = detail::LargeMul<Units>(out, temp);
					e -= small;
				}
			} while (e > 0);
			return out;
		}
		template <size_t Units>
		constexpr detail::LargeInt<Units> LargePow(const detail::LargeInt<Units>& v, uint32_t b, uint32_t e) {
			if (e == 0)
				return v;

			/* check if the base is a power of ten */
			if (b == 10) {
				if (e < detail::MaxPowerTenExponentDegrade)
					return detail::LargePowTen<Units>(v, e);
				return detail::LargePowDef<Units>(v, b, e);
			}

			/* check if the base is a power of two */
			if (b == 2)
				return detail::LargePowTwo<Units>(v, e);
			if ((b & (b - 1)) == 0)
				return detail::LargePowTwo<Units>(v, uint32_t(e * detail::LogBase2[b]));

			/* check if the exponent is considered small */
			if (e <= detail::DigitsIn32Bit[b])
				return detail::LargePowSmall<Units>(v, b, e);

			/* perform the default square-multiply algorithm */
			return detail::LargePowDef<Units>(v, b, e);
		}
		template <size_t Units>
		constexpr void LargeShiftOnce(detail::LargeInt<Units>& n) {
			if (n.size > 0)
				++n.nulls;
		}
		template <size_t Units>
		constexpr detail::PackType LargePopTop(detail::LargeInt<Units>& n, uint32_t magnitude) {
			/* check if the given top is valid, otherwise its an implicit null */
			if (n.size == 0 || n.nulls + n.size <= magnitude)
				return 0;
			detail::PackType top = n.data[--n.size];

			/* remove any new null-tops */
			while (n.size > 0 && n.data[n.size - 1] == 0)
				--n.size;
			if (n.size == 0)
				n.nulls = 0;
			return top;
		}
		template <size_t Units>
		constexpr uint32_t LargeMagnitude(const detail::LargeInt<Units>& n) {
			return n.nulls + n.size;
		}
	}
}
