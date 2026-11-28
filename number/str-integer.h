/* SPDX-License-Identifier: BSD-3-Clause */
/* Copyright (c) 2024-2026 Bjoern Boss Henrichsen */
#pragma once

#include "../common/str-common.h"
#include "../coding/str-coding.h"
#include "str-numcommon.h"

/*
*	Coding-Rules:
*	 - decoding using str::GetAscii<str::CodeError::nothing>, any invalid decodings will simply abort the parsing up to that point
*	 - encoding using str::CodepointTo<str::CodeError::nothing>/str::FastcodeAllTo<str::CodeError::nothing>
*		(character set is so small and essential that every codepage should support it)
*/
namespace str {
	/* to be used for number arguments */
	struct ArgsInt {
		size_t radix = 10;
		str::NumStyle style = str::NumStyle::lower;
	};

	namespace detail {
		template <class Type, class ChType>
		constexpr std::tuple<Type, size_t, bool> ParseRawInteger(const std::basic_string_view<ChType>& view, size_t radix, str::Decoded& dec, bool negative) {
			size_t totalConsumed = 0;
			bool overflow = false;

			/* setup the overflow detection values */
			using UType = std::make_unsigned_t<Type>;
			UType valueLimit = UType(std::numeric_limits<Type>::max());
			if constexpr (std::is_signed_v<Type>) {
				/* ensure that the largest absolute negative value is larger by one than its positive largest value */
				static_assert(-std::numeric_limits<Type>::max() == std::numeric_limits<Type>::min() + 1, "Signed type is expected to use the two's complement");
				if (negative)
					++valueLimit;
			}
			UType valueLastDigit = UType(valueLimit % UType(radix));
			valueLimit = UType(valueLimit / UType(radix));

			/* iterate over the digits and parse them */
			UType value = 0;
			while (dec.cp != str::Invalid) {
				/* check if the codepoint is a valid digit */
				size_t digit = detail::AsciiDigitMap[dec.cp];
				if (digit >= radix)
					break;

				/* update the value and check for an overflow */
				if (value < valueLimit || (value == valueLimit && digit <= valueLastDigit))
					value = UType(value * UType(radix) + UType(digit));
				else
					overflow = true;

				/* mark the characters as consumed and decode the next character */
				totalConsumed += dec.consumed;
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(totalConsumed));
			}

			/* apply the sign and return the value */
			if constexpr (std::is_signed_v<Type>)
				return { Type(negative ? UType(UType(0) - value) : value), totalConsumed, overflow };
			else
				return { value, totalConsumed, overflow };
		}

		template <class Type, class ChType>
		constexpr str::ParsedNum ParseInteger(Type& num, const std::basic_string_view<ChType>& view, size_t radix, bool negative) {
			/* parse the raw value */
			str::Decoded dec = str::GetAscii<str::CodeError::nothing>(view);
			auto [value, totalConsumed, overflow] = detail::ParseRawInteger<Type, ChType>(view, radix, dec, negative);

			/* check if an overflow occurred and setup the overflow value */
			if (!overflow)
				num = value;
			else
				num = (negative ? std::numeric_limits<Type>::min() : std::numeric_limits<Type>::max());

			/* finalize the output structure (string cannot be empty, or will only be empty if a prefix
			*	has already been parsed, in which case the empty string will be considered an error as well) */
			str::ParsedNum out{};
			out.consumed = totalConsumed;
			if (totalConsumed == 0)
				out.result = str::NumResult::invalid;
			else if (overflow)
				out.result = str::NumResult::range;
			else
				out.result = str::NumResult::valid;
			return out;
		}

		template <class NumType>
		constexpr void PrintInteger(auto& sink, NumType num, size_t radix, size_t digitCount, bool addPrefix, bool upperCase) {
			static_assert(sizeof(NumType) <= 8, "Type must be smaller than/equal to 64-bit");

			/* digit map to contain all digits */
			uint8_t digits[sizeof(num) * 8] = { 0 };
			size_t count = 0;

			/* check if a sign needs to be added */
			uint64_t act = 0;
			bool negative = false;
			if constexpr (std::is_signed_v<NumType>) {
				if ((negative = (num < 0)))
					act = uint64_t(0) - uint64_t(int64_t(num));
				else
					act = uint64_t(int64_t(num));
			}
			else
				act = uint64_t(num);

			/* extract the separate digits */
			do {
				digits[count++] = uint8_t(act % radix);
				act /= radix;
			} while (act > 0);

			/* write the sign out */
			if (negative)
				str::CodepointTo<str::CodeError::nothing>(sink, U'-', 1);

			/* check if a prefix should be added */
			if (addPrefix) {
				char32_t c = (upperCase ? detail::PrefixUpper : detail::PrefixLower)[radix];
				if (c != U'_') {
					str::CodepointTo<str::CodeError::nothing>(sink, U'0', 1);
					str::CodepointTo<str::CodeError::nothing>(sink, c, 1);
				}
			}

			/* write the additional null-digits out */
			if (count < digitCount)
				str::CodepointTo<str::CodeError::nothing>(sink, U'0', digitCount - count);


			/* write the digits out */
			const char32_t* digitSet = (upperCase ? detail::DigitUpper : detail::DigitLower);
			while (count > 0)
				str::CodepointTo<str::CodeError::nothing>(sink, digitSet[digits[--count]], 1);
		}
	}

	/* print integer with optional leading [-] for the given radix to the sink */
	constexpr void IntTo(str::IsSink auto&& sink, const str::IsInteger auto& num, str::ArgsInt args = {}) {
		using NumType = std::remove_cvref_t<decltype(num)>;

		/* ensure the radix is valid and print the integer */
		if (args.radix < str::MinRadix || args.radix > str::MaxRadix)
			args.radix = 10;
		bool addPrefix = (args.style == str::NumStyle::lowerWithPrefix || args.style == str::NumStyle::upperWithPrefix);
		bool upperCase = (args.style == str::NumStyle::upper || args.style == str::NumStyle::upperWithPrefix);
		detail::PrintInteger<NumType>(sink, num, args.radix, 0, addPrefix, upperCase);
	}

	/* write the integer to an object of the given sink-type using str::IntTo and return it */
	template <str::IsSink SinkType>
	constexpr SinkType Int(const str::IsInteger auto& num, const str::ArgsInt& args = {}) {
		SinkType sink{};
		str::IntTo(sink, num, args);
		return sink;
	}
}
