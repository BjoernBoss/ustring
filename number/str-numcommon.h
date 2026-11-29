/* SPDX-License-Identifier: BSD-3-Clause */
/* Copyright (c) 2024-2026 Bjoern Boss Henrichsen */
#pragma once

#include "../common/str-common.h"
#include "../coding/str-coding.h"

#include <bit>
#include <tuple>
#include <optional>
#include <cmath>
#include <cerrno>
#include <utility>

namespace str {
	/* check if type is non-bool numeric type */
	template <class Type>
	concept IsNumber = std::is_arithmetic_v<Type> && !std::is_same_v<Type, bool>;
	template <class Type>
	concept IsInteger = std::is_integral_v<Type> && !std::is_same_v<Type, bool>;
	template <class Type>
	concept IsFloat = std::is_floating_point_v<Type>;

	/*
	*	empty: source string was empty
	*	invalid: the value did not describe a well formatted string, as many valid characters as possible are returned as consumed
	*	valid: valid value in range has been parsed
	*	range: the value either underflowed or overflowed the range, but was otherwise valid (value is either set to 0 or [+/-] min/max)
	*/
	enum class NumResult : uint8_t {
		empty,
		invalid,
		valid,
		range
	};

	enum class NumStyle : uint8_t {
		lower,
		upper,
		lowerWithPrefix,
		upperWithPrefix
	};

	template <str::IsNumber Type>
	struct ParsedNumValue {
		Type value = 0;
		size_t consumed = 0;
		str::NumResult result = str::NumResult::empty;
	};

	struct ParsedNum {
		size_t consumed = 0;
		str::NumResult result = str::NumResult::empty;
	};

	/* valid radix range as well as radix indicating float is a hex-float */
	static constexpr size_t MinRadix = 2;
	static constexpr size_t MaxRadix = 36;
	static constexpr size_t HexFloat = std::numeric_limits<size_t>::max();

	namespace detail {
		static constexpr double LogBase2[str::MaxRadix + 1] = {
			0.0000000000000000, 0.0000000000000000, 1.0000000000000000, 1.5849625007211563,
			2.0000000000000000, 2.3219280948873620, 2.5849625007211560, 2.8073549220576040,
			3.0000000000000000, 3.1699250014423126, 3.3219280948873626, 3.4594316186372978,
			3.5849625007211565, 3.7004397181410920, 3.8073549220576037, 3.9068905956085187,
			4.0000000000000000, 4.0874628412503400, 4.1699250014423120, 4.2479275134435850,
			4.3219280948873630, 4.3923174227787610, 4.4594316186372970, 4.5235619560570130,
			4.5849625007211570, 4.6438561897747240, 4.7004397181410930, 4.7548875021634690,
			4.8073549220576040, 4.8579809951275730, 4.9068905956085190, 4.9541963103868760,
			5.0000000000000000, 5.0443941193584530, 5.0874628412503400, 5.1292830169449660,
			5.1699250014423120
		};
		static constexpr uint32_t MagnitudeIn32Bit[str::MaxRadix + 1] = {
			0x00000000, 0x00000000, 0x80000000, 0xcfd41b91, 0x40000000, 0x48c27395, 0x81bf1000, 0x75db9c97,
			0x40000000, 0xcfd41b91, 0x3b9aca00, 0x8c8b6d2b, 0x19a10000, 0x309f1021, 0x57f6c100, 0x98c29b81,
			0x10000000, 0x18754571, 0x247dbc80, 0x3547667b, 0x4c4b4000, 0x6b5a6e1d, 0x94ace180, 0xcaf18367,
			0x0b640000, 0x0e8d4a51, 0x1269ae40, 0x17179149, 0x1cb91000, 0x23744899, 0x2b73a840, 0x34e63b41,
			0x40000000, 0x4cfa3cc1, 0x5c13d840, 0x6d91b519, 0x81bf1000
		};
		static constexpr uint8_t DigitsIn32Bit[str::MaxRadix + 1] = {
			 0,  0, 31, 20, 15, 13, 12, 11,
			10, 10,  9,  9,  8,  8,  8,  8,
			 7,  7,  7,  7,  7,  7,  7,  7,
			 6,  6,  6,  6,  6,  6,  6,  6,
			 6,  6,  6,  6,  6
		};
		static constexpr const char32_t* PrefixLower = U"__b_q___o_d_____x____________________";
		static constexpr const char32_t* PrefixUpper = U"__B_Q___O_D_____X____________________";
		static constexpr const char32_t* DigitLower = U"0123456789abcdefghijklmnopqrstuvwxyz";
		static constexpr uint8_t AsciiDigitMap[detail::AsciiRange] = {
		0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0x0a, 0x0b, 0x0c, 0x0d, 0x0e, 0x0f, 0x10, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18,
		0x19, 0x1a, 0x1b, 0x1c, 0x1d, 0x1e, 0x1f, 0x20, 0x21, 0x22, 0x23, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0x0a, 0x0b, 0x0c, 0x0d, 0x0e, 0x0f, 0x10, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18,
		0x19, 0x1a, 0x1b, 0x1c, 0x1d, 0x1e, 0x1f, 0x20, 0x21, 0x22, 0x23, 0xff, 0xff, 0xff, 0xff, 0xff
		};
		static constexpr const char32_t* DigitUpper = U"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";

		constexpr void PrintPrefix(auto& sink, size_t radix, bool upperCase) {
			char32_t c = (upperCase ? detail::PrefixUpper : detail::PrefixLower)[radix];
			if (c == U'_')
				return;
			str::CodepointTo<str::CodeError::nothing>(sink, U'0', 1);
			str::CodepointTo<str::CodeError::nothing>(sink, c, 1);
		}
	}
}
