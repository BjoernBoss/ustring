/* SPDX-License-Identifier: BSD-3-Clause */
/* Copyright (c) 2024-2026 Bjoern Boss Henrichsen */
#pragma once

#include "../common/str-common.h"
#include "../coding/str-coding.h"
#include "str-numcommon.h"
#include "str-integer.h"
#include "str-float.h"

/*
*	Coding-Rules:
*	 - decoding using str::GetAscii<str::CodeError::nothing>, any invalid decodings will simply abort the parsing up to that point
*	 - encoding using str::CodepointTo<str::CodeError::nothing>/str::FastcodeAllTo<str::CodeError::nothing>
*		(character set is so small and essential that every codepage should support it)
*/
namespace str {
	/*
	*	none: no prefix expected or parsed
	*	optional: consume prefix if it matches the radix
	*	mandatory: fail if no prefix matching the current radix is encountered
	*	overwrite: update the radix if a prefix is detected
	*	detect: fail if no prefix is found and otherwise use it to detect the radix
	*/
	enum class PrefixMode : uint8_t {
		none,
		optional,
		mandatory,
		overwrite,
		detect
	};

	/* to be used for number arguments */
	struct ArgsParse {
		size_t radix = 10;
		str::PrefixMode prefix = str::PrefixMode::none;
	};

	namespace detail {
		struct PrefixParseOut {
			size_t radix = 0;
			size_t signConsumed = 0;
			size_t prefixConsumed = 0;
			bool negative = false;
		};
		template <class Type, class ChType>
		constexpr detail::PrefixParseOut ParseSignAndPrefix(const std::basic_string_view<ChType>& view, bool signOnly) {
			enum class PrState : uint8_t {
				preSign,
				preZero,
				prePrefix
			} state = PrState::preSign;
			detail::PrefixParseOut out;

			size_t prefixConsumed = 0;
			while (true) {
				/* decode the next character */
				auto [cp, consumed] = str::GetAscii<str::CodeError::nothing>(view.substr(out.signConsumed + prefixConsumed));
				if (cp == str::Invalid)
					return out;

				/* check if a sign has been encountered */
				if (state == PrState::preSign) {
					if (cp == U'+' || (std::is_signed_v<Type> && cp == U'-')) {
						out.negative = (cp == U'-');
						out.signConsumed += consumed;
					}
					if (signOnly)
						return out;
					state = PrState::preZero;
					continue;
				}

				/* check if the leading null of the prefix has been encountered */
				prefixConsumed += consumed;
				if (state == PrState::preSign || state == PrState::preZero) {
					if (cp != U'0')
						return out;
					state = PrState::prePrefix;
					continue;
				}

				/* decode the prefix */
				if (cp == U'x' || cp == U'X')
					out.radix = 16;
				else if (cp == U'b' || cp == U'B')
					out.radix = 2;
				else if (cp == U'd' || cp == U'D')
					out.radix = 10;
				else if (cp == U'q' || cp == U'Q')
					out.radix = 4;
				else if (cp == U'o' || cp == U'O')
					out.radix = 8;
				else
					prefixConsumed = 0;
				out.prefixConsumed = prefixConsumed;
				return out;
			}
		}

		template <class Type, class ChType>
		constexpr std::tuple<size_t, bool, bool, bool> SetupParseNum(const std::basic_string_view<ChType>& view, str::ArgsParse& args) {
			bool hexFloat = (args.radix == str::HexFloat);

			/* ensure the radix is valid (set it even for hex-floats in order to ensure the prefix is parsed correctly) */
			if (hexFloat && str::IsFloat<Type>) {
				args.radix = 16;
				if (args.prefix == str::PrefixMode::overwrite)
					args.prefix = str::PrefixMode::optional;
				else if (args.prefix == str::PrefixMode::detect)
					args.prefix = str::PrefixMode::mandatory;
			}
			else if (args.radix < str::MinRadix || args.radix > str::MaxRadix)
				args.radix = 10;

			/* parse the sign and prefix and check if the parsed prefix is valid */
			detail::PrefixParseOut prefixParsed = detail::ParseSignAndPrefix<Type, ChType>(view, args.prefix == str::PrefixMode::none);
			if (args.prefix == str::PrefixMode::mandatory || args.prefix == str::PrefixMode::detect) {
				if (prefixParsed.prefixConsumed == 0 || (args.prefix == str::PrefixMode::mandatory && prefixParsed.radix != args.radix))
					return { prefixParsed.signConsumed, false, hexFloat, prefixParsed.negative };

				/* radix cannot be null, as prefix-consumed must be greater than zero */
				args.radix = prefixParsed.radix;
			}

			/* check if the prefix might change the radix or check that it matches the actual radix */
			else if (args.prefix == str::PrefixMode::overwrite && prefixParsed.radix != 0)
				args.radix = prefixParsed.radix;
			else if (prefixParsed.radix != args.radix)
				prefixParsed.prefixConsumed = 0;
			return { prefixParsed.prefixConsumed + prefixParsed.signConsumed, true, hexFloat, prefixParsed.negative };
		}
	}

	/*
	*	Parse the next integer/float with an optional leading sign and optional prefix for the radix (prefixes: [0b/0q/0o/0d/0x])
	*	Use the radix for the mantissa, exponent, and base of floats. (Use str::HexFloat-radix to parse hex-floats)
	*		=> Fox hex-floats, overwrite/detect-prefix modes will be mapped to the other modes
	*
	*	Returns maximum possible value on range-errors (sign will be preserved)
	*
	*	r: any valid digit for given radix (lower or upper case)
	*	integer: [\+\-]?(0[bBqQoOdDxX])?r+
	*	float: [\+\-]?(0[bBqQoOdDxX])?(r*(r\.|\.r)r*)([eEpP^][\+\-]?r+)?
	*	hex-floats: [\+\-]?(0[xX])?(h*(h\.|\.h)h*)([pP][\+\-]?d+)?
	*		- with h any hex-digit, and d any decimal-digit
	*/
	template <str::IsNumber Type>
	constexpr str::ParsedNum ParseNumTo(const str::IsStr auto& source, Type& num, str::ArgsParse args = {}) {
		using ChType = str::StringChar<decltype(source)>;

		/* check if the string is empty */
		std::basic_string_view<ChType> view{ source };
		if (view.empty()) {
			num = 0;
			return { 0, str::NumResult::empty };
		}

		/* skip the sign and prefix and patch the args */
		auto [consumed, valid, hexFloat, negative] = detail::SetupParseNum<Type, ChType>(view, args);
		if (!valid) {
			num = 0;
			return { consumed, str::NumResult::invalid };
		}

		/* parse the integer or float and add the sign/prefix consumed characters to the overall consumed characters */
		str::ParsedNum out{};
		if constexpr (std::is_integral_v<Type>)
			out = detail::ParseInteger<Type, ChType>(num, view.substr(consumed), args.radix, negative);
		else
			out = detail::ParseFloat<Type, ChType>(num, view.substr(consumed), args.radix, negative, hexFloat);
		out.consumed += consumed;
		return out;
	}

	/* parse the next integer/float using str::ParseNumTo and return it as one structure */
	template <str::IsNumber Type>
	constexpr str::ParsedNumValue<Type> ParseNum(const str::IsStr auto& source, const str::ArgsParse& args = {}) {
		Type num = 0;
		auto [consumed, result] = str::ParseNumTo<Type>(source, num, args);
		return str::ParsedNumValue<Type>{ num, consumed, result };
	}

	/* parse the entire string as integer/float using str::ParseNumTo and return the value, if the
	*	string was fully consumed and fit into the type, and otherwise return std::nullopt */
	template <str::IsNumber Type>
	constexpr std::optional<Type> ParseNumAll(const str::IsStr auto& source, const str::ArgsParse& args = {}) {
		using ChType = str::StringChar<decltype(source)>;
		std::basic_string_view<ChType> view{ source };

		/* parse the number as far as possible */
		Type num = 0;
		auto [consumed, result] = str::ParseNumTo<Type>(view, num, args);

		/* check if no error occurred and the entire string has been consumed */
		if (result == str::NumResult::valid && consumed == view.size())
			return num;
		return std::nullopt;
	}

	/* return an empty local string or a string containg the prefix for the corresponding radix (hex-float radix will result in radix-16) */
	constexpr str::Local<char32_t, 2> MakePrefix(size_t radix, bool upperCase = false) {
		str::Local<char32_t, 2> out;
		if (radix == str::HexFloat)
			radix = 16;
		else if (radix < str::MinRadix || radix > str::MaxRadix)
			radix = 10;

		/* lookup the prefix-character and check if it exists */
		char32_t c = (upperCase ? detail::PrefixUpper : detail::PrefixLower)[radix];
		if (c == U'_')
			return out;

		/* add the characters to the string and return it */
		out.push_back(U'0');
		out.push_back(c);
		return out;
	}
}
