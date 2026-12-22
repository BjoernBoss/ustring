/* SPDX-License-Identifier: BSD-3-Clause */
/* Copyright (c) 2025-2026 Bjoern Boss Henrichsen */
#pragma once

#include "../common/str-common.h"
#include "../number/str-number.h"

/*
*	Si-Values are double based.
*
*	While si-values respect all boundaries and rounding constraints,
*		it does not guarantee as precise conversions, as str-number does.
*	It is not designed for accurate value handling, but rather for convenience.
*	Specifically: normal double multiplications and divisions are used for applying the scale.
*		This may result in minor loss of precision in the least significant digits.
*		In conclusion:
*			str::SiParseNum(str::SiValue(x)) is not always x (for given precision)
*		while:
*			str::ParseNum(str::Float(x)) will always be x (for given precision)
*
*	Coding-Rules:
*	 - decoding rules of str-number
*	 - encoding using str::CodepointTo<str::CodeError::nothing>/str::FastcodeAllTo<str::CodeError::nothing> and of str-number
*		(character set is so small and essential that every codepage should support it)
*/
namespace str {
	/*
	*	decimal: decimal si-scale is expected
	*	binary: binary si-scale is expected
	*	detect: check if it might be a binary si-scale, otherwise only detect a decimal si-scale
	*/
	enum class SiScaleMode : uint8_t {
		decimal,
		binary,
		detect
	};

	/* si scale description (empty prefix implies no prefix, scale will be 1, otherwise always size of 1 for decimal, and size of 2 for
	*	binary, and scale will be set accordingly; bounds indicates if the value was too small/large for any bound to be selected) */
	struct SiScale {
		str::Local<char32_t, 2> prefix;
		double scale = 1.0;
		bool bounds = false;
	};

	/* allowed si-precision bounds, which allow for accurately produced results through the used internal type */
	static constexpr size_t SiMinPrecision = 1;
	static constexpr size_t SiMaxPrecision = 12;

	namespace detail {
		using SiBaseType = double;

		static constexpr const char32_t SiPrefixNullChar = U'_';
		static constexpr size_t SiCenterValue = 10;
		static constexpr size_t SiNumScales = 21;
		static constexpr detail::SiBaseType SiRadix = 10.0;

		struct SiPrefixEntry {
			/* base10, base2 */
			detail::SiBaseType scale[2] = { 0 };
			intptr_t exponent[2] = { 0 };

			/* ascii-lower, ascii-upper, unicode-lower, unicode-upper */
			char32_t detect[4] = { 0 };

			/* base10, base2 */
			char32_t ascii[2] = { 0 };
			char32_t unicode[2] = { 0 };
		};
		static constexpr detail::SiPrefixEntry SiEntries[detail::SiNumScales] = {
			detail::SiPrefixEntry{.scale = { 1.0e-30, 0x1p-100 }, .exponent = { -30, -100 }, .detect = { U'q', U'q', U'q', U'q' }, .ascii = { U'q', U'q' }, .unicode = { U'q', U'q' } },
			detail::SiPrefixEntry{.scale = { 1.0e-27, 0x1p-90 }, .exponent = { -27, -90 }, .detect = { U'r', U'r', U'r', U'r' }, .ascii = { U'r', U'r' }, .unicode = { U'r', U'r' } },
			detail::SiPrefixEntry{.scale = { 1.0e-24, 0x1p-80 }, .exponent = { -24, -80 }, .detect = { U'y', U'y', U'y', U'y' }, .ascii = { U'y', U'y' }, .unicode = { U'y', U'y' } },
			detail::SiPrefixEntry{.scale = { 1.0e-21, 0x1p-70 }, .exponent = { -21, -70 }, .detect = { U'z', U'z', U'z', U'z' }, .ascii = { U'z', U'z' }, .unicode = { U'z', U'z' } },
			detail::SiPrefixEntry{.scale = { 1.0e-18, 0x1p-60 }, .exponent = { -18, -60 }, .detect = { U'a', U'A', U'a', U'A' }, .ascii = { U'a', U'a' }, .unicode = { U'a', U'a' } },
			detail::SiPrefixEntry{.scale = { 1.0e-15, 0x1p-50 }, .exponent = { -15, -50 }, .detect = { U'f', U'F', U'f', U'F' }, .ascii = { U'f', U'f' }, .unicode = { U'f', U'f' } },
			detail::SiPrefixEntry{.scale = { 1.0e-12, 0x1p-40 }, .exponent = { -12, -40 }, .detect = { U'p', U'p', U'p', U'p' }, .ascii = { U'p', U'p' }, .unicode = { U'p', U'p' } },
			detail::SiPrefixEntry{.scale = { 1.0e-9, 0x1p-30 }, .exponent = { -9, -30 }, .detect = { U'n', U'N', U'n', U'N' }, .ascii = { U'n', U'n' }, .unicode = { U'n', U'n' } },
			detail::SiPrefixEntry{.scale = { 1.0e-6, 0x1p-20 }, .exponent = { -6, -20 }, .detect = { U'u', U'U', U'\u00b5', U'\u039c' }, .ascii = { U'u', U'u' }, .unicode = { U'\u00b5', U'\u00b5' } },
			detail::SiPrefixEntry{.scale = { 1.0e-3, 0x1p-10 }, .exponent = { -3, -10 }, .detect = { U'm', U'm', U'm', U'm' }, .ascii = { U'm', U'm' }, .unicode = { U'm', U'm' } },
			detail::SiPrefixEntry{.scale = { 1.0, 1.0 }, .exponent = { 0, 0 },
				.detect = { detail::SiPrefixNullChar, detail::SiPrefixNullChar, detail::SiPrefixNullChar, detail::SiPrefixNullChar },
				.ascii = { detail::SiPrefixNullChar, detail::SiPrefixNullChar }, .unicode = { detail::SiPrefixNullChar, detail::SiPrefixNullChar }
			},
			detail::SiPrefixEntry{.scale = { 1.0e+3, 0x1p+10 }, .exponent = { +3, +10 }, .detect = { U'k', U'K', U'k', U'K' }, .ascii = { U'k', U'K' }, .unicode = { U'k', U'K' } },
			detail::SiPrefixEntry{.scale = { 1.0e+6, 0x1p+20 }, .exponent = { +6, +20 }, .detect = { U'M', U'M', U'M', U'M' }, .ascii = { U'M', U'M' }, .unicode = { U'M', U'M' } },
			detail::SiPrefixEntry{.scale = { 1.0e+9, 0x1p+30 }, .exponent = { +9, +30 }, .detect = { U'g', U'G', U'g', U'G' }, .ascii = { U'G', U'G' }, .unicode = { U'G', U'G' } },
			detail::SiPrefixEntry{.scale = { 1.0e+12, 0x1p+40 }, .exponent = { +12, +40 }, .detect = { U't', U'T', U't', U'T' }, .ascii = { U'T', U'T' }, .unicode = { U'T', U'T' } },
			detail::SiPrefixEntry{.scale = { 1.0e+15, 0x1p+50 }, .exponent = { +15, +50 }, .detect = { U'P', U'P', U'P', U'P' }, .ascii = { U'P', U'P' }, .unicode = { U'P', U'P' } },
			detail::SiPrefixEntry{.scale = { 1.0e+18, 0x1p+60 }, .exponent = { +18, +60 }, .detect = { U'e', U'E', U'e', U'E' }, .ascii = { U'E', U'E' }, .unicode = { U'E', U'E' } },
			detail::SiPrefixEntry{.scale = { 1.0e+21, 0x1p+70 }, .exponent = { +21, +70 }, .detect = { U'Z', U'Z', U'Z', U'Z' }, .ascii = { U'Z', U'Z' }, .unicode = { U'Z', U'Z' } },
			detail::SiPrefixEntry{.scale = { 1.0e+24, 0x1p+80 }, .exponent = { +24, +80 }, .detect = { U'Y', U'Y', U'Y', U'Y' }, .ascii = { U'Y', U'Y' }, .unicode = { U'Y', U'Y' } },
			detail::SiPrefixEntry{.scale = { 1.0e+27, 0x1p+90 }, .exponent = { +27, +90 }, .detect = { U'R', U'R', U'R', U'R' }, .ascii = { U'R', U'R' }, .unicode = { U'R', U'R' } },
			detail::SiPrefixEntry{.scale = { 1.0e+30, 0x1p+100 }, .exponent = { +30, +100 }, .detect = { U'Q', U'Q', U'Q', U'Q' }, .ascii = { U'Q', U'Q' }, .unicode = { U'Q', U'Q' } },
		};
		static constexpr detail::SiBaseType SiLimits[2] = { 1.0e+33, 0x1p+110 };
		static constexpr intptr_t SiScaleStep[2] = { 1000, 1024 };
		static constexpr intptr_t SiExpDelta[2] = { 3, 10 };

		static constexpr const char32_t SiPrefixBinaryIndicator = U'i';
		static constexpr const char32_t SiPrefixBinaryDetectU = U'i';
		static constexpr const char32_t SiPrefixBinaryDetectL = U'I';

		struct ParsedSiScale {
			size_t consumed = 0;
			detail::SiBaseType scale = 1.0;
			intptr_t exponent = 0;
			bool binary = false;
		};
		template <class ChType>
		constexpr detail::ParsedSiScale ParseSiScale(const std::basic_string_view<ChType>& source, str::SiScaleMode scale) {
			const detail::SiPrefixEntry* siEntries = detail::SiEntries;

			/* extract the first token (implicitly checks for empty strings) */
			auto [cp, consumed] = str::GetCodepoint<str::CodeError::nothing>(source);
			if (cp == str::Invalid)
				return detail::ParsedSiScale{};

			/* find the matching token and check if any have been found */
			size_t index = 0;
			while (index < detail::SiNumScales && (cp == detail::SiPrefixNullChar || std::ranges::find(siEntries[index].detect, cp) == std::end(siEntries[index].detect)))
				++index;
			if (index == detail::SiNumScales)
				return detail::ParsedSiScale{};

			/* check if a binary scale is to be found */
			bool binary = false;
			if (scale != str::SiScaleMode::decimal) {
				auto [_cp, _consumed] = str::GetCodepoint<str::CodeError::nothing>(source.substr(consumed));

				/* check if a valid indicator was found and consume it */
				if (_cp == detail::SiPrefixBinaryDetectU || _cp == detail::SiPrefixBinaryDetectL) {
					consumed += _consumed;
					binary = true;
				}
				else if (scale == str::SiScaleMode::binary)
					return detail::ParsedSiScale{};
			}

			/* return the parsed and extracted scaling */
			size_t typeIndex = (binary ? 1 : 0);
			return detail::ParsedSiScale{ .consumed = consumed, .scale = siEntries[index].scale[typeIndex], .exponent = siEntries[index].exponent[typeIndex], .binary = false };
		}

		inline constexpr bool RoundingReachesNext(detail::SiBaseType value, size_t digits, detail::SiBaseType bound) {
			detail::SiBaseType scaled = (value / bound), limit = 1.0;

			/* check if the value could reach the next bound when rounded */
			if (scaled * detail::SiRadix < 1.0)
				return false;

			/* compute the accurate rounding limit for the requested number of digits */
			for (size_t i = 0; i < digits; ++i)
				limit *= detail::SiRadix;

			/* check if the rounded value will reach the next bound */
			return (std::nearbyint(scaled * limit) >= limit);
		}

		template <class Type>
		str::SiScale GetSiScale(const Type& num, bool asciiOnly, bool binarySystem, size_t precision) {
			/* check if the value is invalid */
			if constexpr (str::IsFloat<Type>) {
				if (!std::isfinite(num))
					return str::SiScale{};
			}

			/* convert the value and ensure its unsigned and not zero */
			detail::SiBaseType value = detail::NumAbs(static_cast<detail::SiBaseType>(num));
			if (value == 0.0)
				return str::SiScale{};

			/* find the index of the first scale, for which the value is >= its lower bound */
			size_t typeIndex = (binarySystem ? 1 : 0), indexToUse = detail::SiCenterValue;
			if (value >= 1.0) {
				while (indexToUse + 1 < detail::SiNumScales && value >= detail::SiEntries[indexToUse + 1].scale[typeIndex])
					++indexToUse;
			}
			else while (indexToUse > 0 && value < detail::SiEntries[indexToUse].scale[typeIndex])
				--indexToUse;

			/* check if the value, rounded to the precision, reaches the next scale, and otherwise validate the value limits */
			if (indexToUse < detail::SiNumScales - 1) {
				/* check if the next value can be reached when rounded */
				if (detail::RoundingReachesNext(value, precision, detail::SiEntries[indexToUse + 1].scale[typeIndex]))
					++indexToUse;

				/* check if the value is too small to even reach the first value */
				else if (!detail::RoundingReachesNext(value, precision, detail::SiEntries[0].scale[typeIndex]))
					return str::SiScale{ .bounds = true };
			}

			/* check if the value is larger than the upper limit */
			else if (detail::RoundingReachesNext(value, precision, detail::SiLimits[typeIndex]))
				return str::SiScale{ .bounds = true };

			/* setup the prefix type */
			if (indexToUse == detail::SiCenterValue)
				return str::SiScale{};
			const detail::SiPrefixEntry& siEntry = detail::SiEntries[indexToUse];
			str::SiScale out = { .prefix = { 1, (asciiOnly ? siEntry.ascii : siEntry.unicode)[typeIndex] }, .scale = siEntry.scale[typeIndex] };
			if (binarySystem)
				out.prefix.push_back(detail::SiPrefixBinaryIndicator);
			return out;
		}

		template <class ChType, class Type>
		std::tuple<size_t, str::NumResult, bool>  ParseSiNumber(const std::basic_string_view<ChType>& source, Type& num, const str::ArgsParse& numArgs, str::SiScaleMode mode) {
			/* try to parse the number as its native type */
			auto [consumed, result] = str::ParseNumTo(source, num, numArgs);
			if (result != str::NumResult::valid && result != str::NumResult::range)
				return { consumed, result, false };

			/* check if a scale exists and parse it */
			detail::ParsedSiScale siScale = detail::ParseSiScale<ChType>(source.substr(consumed), mode);
			consumed += siScale.consumed;
			size_t typeIndex = (siScale.binary ? 1 : 0);

			/* no need to apply a result on range-errors, empty exponents, or zero values */
			if (result == str::NumResult::range || siScale.exponent == 0)
				return { consumed, result, (siScale.consumed > 0) };

			/* handle the type if its a float */
			if constexpr (str::IsFloat<Type>) {
				/* check if the value is not finite, in which case the scale does not need to be applied */
				if (!std::isfinite(num))
					return { consumed, result, (siScale.consumed > 0) };

				/* apply the scale and check if the value has not overflown/underflown */
				num *= siScale.scale;
				if (!std::isfinite(num) || num == 0)
					return { consumed, str::NumResult::range, (siScale.consumed > 0) };
			}

			else {
				using CType = std::conditional_t<(sizeof(intptr_t) > sizeof(Type)), intptr_t, Type>;
				CType step = static_cast<CType>(detail::SiScaleStep[typeIndex]);
				CType lLimit = static_cast<CType>(std::numeric_limits<Type>::min()) / step, uLimit = static_cast<CType>(std::numeric_limits<Type>::max()) / step;

				/* for integers, apply the scale manually, and check if the integer could
				*	overflow/underflow (underflow only, if it becomes zero; is also lossy for floats) */
				while (siScale.exponent != 0) {
					if (siScale.exponent < 0) {
						num = static_cast<Type>(static_cast<CType>(num) / step);
						siScale.exponent += detail::SiExpDelta[typeIndex];
						if (num == 0)
							return { consumed, str::NumResult::range, (siScale.consumed > 0) };
					}
					else {
						if (num < lLimit || num > uLimit)
							return { consumed, str::NumResult::range, (siScale.consumed > 0) };
						num = static_cast<Type>(static_cast<CType>(num) * step);
						siScale.exponent -= detail::SiExpDelta[typeIndex];
					}
				}
			}
			return { consumed, result, (siScale.consumed > 0) };
		}
	}

	/* to be used for si-value arguments (rounded to the precision-number of digits) */
	struct ArgsSiMake {
		size_t precision = 4;
		bool asciiOnly = false;
		bool binarySystem = false;
	};
	struct ArgsSiParse {
		size_t radix = 10;
		str::PrefixMode prefix = str::PrefixMode::none;
		str::SiScaleMode scale = str::SiScaleMode::decimal;
	};
	struct ArgsSiValue {
		size_t precision = 4;
		bool asciiOnly = false;
		bool binarySystem = false;
		bool fillDigits = false;
	};

	/* match the number to the corresponding si-scale type, such that the value is less than 1 of the next scale
	*	(supported units: Q, R, Y, Z, E, P, T, G, M, k, m, u, n, p, f, a, z, y, r, q; if ascii-only, 'u' is used for micro,
	*	instead of U+00b5; if binary-system, use [2^10, 2^20, ...], otherwise use normal scale [10^3, 10^6, ...]) */
	constexpr str::SiScale SiMakeScale(const str::IsNumber auto& num, str::ArgsSiMake args = {}) {
		using NumType = std::remove_cvref_t<decltype(num)>;
		size_t precision = std::clamp<size_t>(args.precision, str::SiMinPrecision, str::SiMaxPrecision);
		return detail::GetSiScale<NumType>(num, args.asciiOnly, args.binarySystem, precision);
	}

	/* parse the next number as a float and respect and apply the corresponding si-scale (will be parsed as a
	*	double and converted to the destination type, while checking for value overflows and boundary issues) */
	template <str::IsNumber Type>
	constexpr str::ParsedNum SiParseNumTo(const str::IsStr auto& source, Type& num, str::ArgsSiParse args = {}) {
		using ChType = str::StringChar<decltype(source)>;
		std::basic_string_view<ChType> view{ source };
		str::ArgsParse numArgs{ .radix = args.radix, .prefix = args.prefix };

		/* try to parse the number as its native type */
		auto [consumed, result, siScale] = detail::ParseSiNumber<ChType, Type>(view, num, numArgs, args.scale);

		/* check if the value should also be parsed as the floating type, in case its a fractional value */
		if (str::IsInteger<Type> && consumed < view.size() && !siScale) do {
			detail::SiBaseType value{};
			auto [_consumed, _result, _siScale] = detail::ParseSiNumber<ChType, detail::SiBaseType>(view, value, numArgs, args.scale);

			/* check if more of the string was parsed, in which case this value needs to be applied */
			if (_consumed <= consumed || (_result != str::NumResult::valid && _result != str::NumResult::range))
				break;
			consumed = _consumed, result = _result;
			if (_result == str::NumResult::range) {
				num = (value == 0 ? 0 : (value < 0 ? -1 : 1));
				break;
			}

			/* check if the value is trivial */
			if (value == 0) {
				num = 0;
				break;
			}

			/* check if the value cannot be represented by the corresponding type */
			if (!std::isfinite(value)) {
				result = str::NumResult::invalid;
				break;
			}
			if (value < 0 && !std::is_signed_v<Type>) {
				num = 0;
				result = str::NumResult::range;
				break;
			}

			/* check if the value can fit into the destination type */
			detail::SiBaseType highest = 1.0;
			for (int i = 0; i < std::numeric_limits<Type>::digits; ++i)
				highest *= 2.0;
			if (value < static_cast<detail::SiBaseType>(std::numeric_limits<Type>::lowest()) || value >= highest) {
				num = (value < 0 ? -1 : 1);
				result = str::NumResult::range;
				break;
			}

			/* check if the value underflowed */
			num = static_cast<Type>(value);
			if (num == 0) {
				result = str::NumResult::range;
				break;
			}
		} while (false);

		/* translate the error into correspondingly sized values */
		if (result == str::NumResult::valid)
			return str::ParsedNum{ consumed, result };
		if (result != str::NumResult::range) {
			num = 0;
			return str::ParsedNum{ consumed, result };
		}

		/* setup the underflown/overflown range error */
		if (num != 0) {
			if constexpr (str::IsInteger<Type>)
				num = (num < 0 ? std::numeric_limits<Type>::min() : std::numeric_limits<Type>::max());
			else
				num = (num < 0 ? -std::numeric_limits<Type>::infinity() : std::numeric_limits<Type>::infinity());
		}
		return str::ParsedNum{ consumed, str::NumResult::range };
	}

	/* parse the next number using str::ParseNumTo and respect the corresponding si-scale and return it as one structure */
	template <str::IsNumber Type>
	constexpr str::ParsedNumValue<Type> SiParseNum(const str::IsStr auto& source, const str::ArgsSiParse args = {}) {
		Type num = 0;
		auto [consumed, result] = str::SiParseNumTo<Type>(source, num, args);
		return str::ParsedNumValue<Type>{ num, consumed, result };
	}

	/* parse the entire string as number using str::ParseNumTo and respect the corresponding si-scale and return
	*	the value, if the string was fully consumed and fit into the type, and otherwise return std::nullopt */
	template <str::IsNumber Type>
	constexpr std::optional<Type> SiParseNumAll(const str::IsStr auto& source, const str::ArgsSiParse args = {}) {
		using ChType = str::StringChar<decltype(source)>;
		std::basic_string_view<ChType> view{ source };

		/* parse the number as far as possible */
		Type num = 0;
		auto [consumed, result] = str::SiParseNumTo<Type>(view, num, args);

		/* check if no error occurred and the entire string has been consumed */
		if (result == str::NumResult::valid && consumed == view.size())
			return num;
		return std::nullopt;
	}

	/* print value with optional leading [-] for the digit-count with si-scale prefix to the sink */
	constexpr void SiValueTo(str::IsSink auto&& sink, const str::IsNumber auto& num, str::ArgsSiValue args = {}) {
		using NumType = std::remove_cvref_t<decltype(num)>;

		/* setup the scale to be used and the actual value */
		size_t precision = std::clamp<size_t>(args.precision, str::SiMinPrecision, str::SiMaxPrecision);
		str::SiScale scale = detail::GetSiScale<NumType>(num, args.asciiOnly, args.binarySystem, precision);
		detail::SiBaseType value = static_cast<detail::SiBaseType>(num) / scale.scale;

		/* check if the value was too small/large, in which case scientific notation will be used */
		if (scale.bounds)
			str::FloatTo(sink, value, { .precision = precision, .fltStyle = (args.fillDigits ? str::FloatStyle::scientificFullFrac : str::FloatStyle::scientificShortInt), .significance = true });

		/* write the scaled value out */
		else {
			str::FloatTo(sink, value, { .precision = precision, .fltStyle = (args.fillDigits ? str::FloatStyle::fixedFullFrac : str::FloatStyle::fixedShortInt), .significance = true });
			str::FastcodeAllTo<str::CodeError::nothing>(sink, scale.prefix);
		}
	}

	/* write the value to an object of the given sink-type using str::SiValueTo and return it */
	template <str::IsSink SinkType>
	constexpr SinkType SiValue(const str::IsNumber auto& num, const str::ArgsSiValue args = {}) {
		SinkType sink{};
		str::SiValueTo(sink, num, args);
		return sink;
	}
}
