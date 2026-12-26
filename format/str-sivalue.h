/* SPDX-License-Identifier: BSD-3-Clause */
/* Copyright (c) 2025-2026 Bjoern Boss Henrichsen */
#pragma once

#include "../common/str-common.h"
#include "../number/str-number.h"

/*
*	Si-Values are designed for human interactions.
*
*	While si-values respect all boundaries and rounding constraints,
*		it does not guarantee as precise conversions, as str-number does.
*	It is not designed for accurate value handling, but rather for convenience,
*		and hence uses erroneous multiplications/divisions.
*	Values are accurate, but lossy for integers (i.e. 5001m becomes 5), and are
*		not fully accurate for floats, due to errors by multiplications/divisions.
*	Precision is handled and based on the rounded scaled value.
*	Binary scale is defined for positive exponent scalings, otherwise it defaults to the normal si-scale.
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

	/* si scale description (empty prefix implies no prefix, magnitude will be 1; otherwise prefix contains string and value will either need to
	*	be multiplied or divided by magnitude, based on positive; bounds indicates if the value was too small/large for any bound to be selected) */
	struct SiScale {
		str::Local<char32_t, 2> prefix;
		double magnitude = 1.0;
		bool positive = false;
		bool bounds = false;
	};

	/* allowed si-precision bounds, which allow for accurately produced results
	*	through the used internal type and the common default precision used */
	static constexpr size_t SiMinPrecision = 1;
	static constexpr size_t SiDefPrecision = 4;
	static constexpr size_t SiMaxPrecision = 12;

	namespace detail {
		using SiBaseType = double;
	}

	/* type used for printing certain si-scaled value */
	template <str::IsNumber Type>
	using SiScaleType = std::common_type_t<detail::SiBaseType, Type>;

	namespace detail {
		static constexpr const char32_t SiPrefixNullChar = U'_';
		static constexpr size_t SiCenterValue = 10;
		static constexpr size_t SiNumScales = 21;
		static constexpr detail::SiBaseType SiRadix = 10.0;

		struct SiPrefixEntry {
			/* base10, base2 */
			detail::SiBaseType magnitude[2] = { 0 };
			intptr_t exponent[2] = { 0 };

			/* any: both -exp and +exp; pos: only +exp */
			const char32_t* anyDetect = U"";
			const char32_t* posDetect = U"";

			/* base10, base2 */
			char32_t ascii[2] = { 0 };
			char32_t unicode[2] = { 0 };
		};
		static constexpr detail::SiPrefixEntry SiEntries[detail::SiNumScales] = {
			detail::SiPrefixEntry{.magnitude = { 1.0e+30, 0.0 }, .exponent = { -30, 0 }, .anyDetect = U"q", .ascii = { U'q', U'q' }, .unicode = { U'q', U'q' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+27, 0.0 }, .exponent = { -27, 0 }, .anyDetect = U"r", .ascii = { U'r', U'r' }, .unicode = { U'r', U'r' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+24, 0.0 }, .exponent = { -24, 0 }, .anyDetect = U"y", .ascii = { U'y', U'y' }, .unicode = { U'y', U'y' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+21, 0.0 }, .exponent = { -21, 0 }, .anyDetect = U"z", .ascii = { U'z', U'z' }, .unicode = { U'z', U'z' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+18, 0.0 }, .exponent = { -18, 0 }, .anyDetect = U"aA", .ascii = { U'a', U'a' }, .unicode = { U'a', U'a' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+15, 0.0 }, .exponent = { -15, 0 }, .anyDetect = U"fF", .ascii = { U'f', U'f' }, .unicode = { U'f', U'f' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+12, 0.0 }, .exponent = { -12, 0 }, .anyDetect = U"p", .ascii = { U'p', U'p' }, .unicode = { U'p', U'p' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+9, 0.0 }, .exponent = { -9, 0 }, .anyDetect = U"nN", .ascii = { U'n', U'n' }, .unicode = { U'n', U'n' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+6, 0.0 }, .exponent = { -6, 0 }, .anyDetect = U"uU\u00b5\u03bc", .ascii = { U'u', U'u' }, .unicode = { U'\u00b5', U'\u00b5' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+3, 0.0 }, .exponent = { -3, 0 }, .anyDetect = U"m", .ascii = { U'm', U'm' }, .unicode = { U'm', U'm' } },
			detail::SiPrefixEntry{.magnitude = { 1.0, 1.0 }, .exponent = { 0, 0 },
				.ascii = { detail::SiPrefixNullChar, detail::SiPrefixNullChar }, .unicode = { detail::SiPrefixNullChar, detail::SiPrefixNullChar }
			},
			detail::SiPrefixEntry{.magnitude = { 1.0e+3, 0x1p+10 }, .exponent = { +3, +10 }, .anyDetect = U"kK", .posDetect = U"kK", .ascii = { U'k', U'K' }, .unicode = { U'k', U'K' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+6, 0x1p+20 }, .exponent = { +6, +20 }, .anyDetect = U"M", .posDetect = U"mM", .ascii = { U'M', U'M' }, .unicode = { U'M', U'M' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+9, 0x1p+30 }, .exponent = { +9, +30 }, .anyDetect = U"gG", .posDetect = U"gG", .ascii = { U'G', U'G' }, .unicode = { U'G', U'G' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+12, 0x1p+40 }, .exponent = { +12, +40 }, .anyDetect = U"tT", .posDetect = U"tT", .ascii = { U'T', U'T' }, .unicode = { U'T', U'T' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+15, 0x1p+50 }, .exponent = { +15, +50 }, .anyDetect = U"P", .posDetect = U"pP", .ascii = { U'P', U'P' }, .unicode = { U'P', U'P' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+18, 0x1p+60 }, .exponent = { +18, +60 }, .anyDetect = U"eE", .posDetect = U"eE", .ascii = { U'E', U'E' }, .unicode = { U'E', U'E' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+21, 0x1p+70 }, .exponent = { +21, +70 }, .anyDetect = U"Z", .posDetect = U"zZ", .ascii = { U'Z', U'Z' }, .unicode = { U'Z', U'Z' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+24, 0x1p+80 }, .exponent = { +24, +80 }, .anyDetect = U"Y", .posDetect = U"yY", .ascii = { U'Y', U'Y' }, .unicode = { U'Y', U'Y' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+27, 0x1p+90 }, .exponent = { +27, +90 }, .anyDetect = U"R", .posDetect = U"rR", .ascii = { U'R', U'R' }, .unicode = { U'R', U'R' } },
			detail::SiPrefixEntry{.magnitude = { 1.0e+30, 0x1p+100 }, .exponent = { +30, +100 }, .anyDetect = U"Q", .posDetect = U"qQ", .ascii = { U'Q', U'Q' }, .unicode = { U'Q', U'Q' } },
		};
		static constexpr intptr_t SiScaleStep[2] = { 1000, 1024 };
		static constexpr intptr_t SiExpDelta[2] = { 3, 10 };

		static constexpr const char32_t SiPrefixBinaryIndicator = U'i';
		static constexpr const char32_t SiPrefixBinaryDetectL = U'i';
		static constexpr const char32_t SiPrefixBinaryDetectU = U'I';

		struct ParsedSiScale {
			size_t consumed = 0;
			detail::SiBaseType magnitude = 1.0;
			intptr_t exponent = 0;
			bool binary = false;
		};
		template <class ChType>
		constexpr detail::ParsedSiScale ParseSiScale(const std::basic_string_view<ChType>& source, str::SiScaleMode scale, bool positive) {
			const detail::SiPrefixEntry* siEntries = detail::SiEntries;

			/* extract the first token (implicitly checks for empty strings) */
			auto [cp, consumed] = str::GetCodepoint<str::CodeError::nothing>(source);
			if (cp == str::Invalid)
				return detail::ParsedSiScale{};

			/* find the matching token and check if any have been found */
			size_t index = 0;
			while (index < detail::SiNumScales && std::u32string_view{ positive ? siEntries[index].posDetect : siEntries[index].anyDetect }.find(cp) == std::u32string_view::npos)
				++index;
			if (index == detail::SiNumScales)
				return detail::ParsedSiScale{};

			/* check if a binary scale is to be found (only exists for positive scales) */
			bool binary = false;
			if (scale != str::SiScaleMode::decimal && index > detail::SiCenterValue) {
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
			return detail::ParsedSiScale{ .consumed = consumed, .magnitude = siEntries[index].magnitude[typeIndex], .exponent = siEntries[index].exponent[typeIndex], .binary = binary };
		}

		inline constexpr bool RoundingReachesNext(detail::SiBaseType scaled, size_t digits, detail::SiBaseType step) {
			if (scaled >= step)
				return true;

			/* count the number of digits in the integer component */
			size_t intDigits = 0;
			for (detail::SiBaseType limit = 1.0; scaled >= limit; limit *= detail::SiRadix)
				++intDigits;

			/* compute the magnitude between the integer component and the last printed digit (i.e. the rounding position) */
			detail::SiBaseType magnitude = 1.0;
			for (size_t i = std::min<size_t>(digits, intDigits); i < std::max<size_t>(digits, intDigits); ++i)
				magnitude *= detail::SiRadix;

			/* check if the correspondingly rounded value will reach the next step (accurate for currently scaled value) */
			if (digits >= intDigits)
				return (std::nearbyint(scaled * magnitude) >= step * magnitude);
			return (std::nearbyint(scaled / magnitude) * magnitude >= step);
		}

		template <class Type>
		str::SiScale GetSiScale(const Type& num, bool asciiOnly, bool binarySystem, size_t precision) {
			/* check if the value is invalid */
			if constexpr (str::IsFloat<Type>) {
				if (!std::isfinite(num))
					return str::SiScale{};
			}

			/* convert the value and ensure its unsigned and not zero (will only become
			*	zero through the conversion, if it is too small for the base-type) */
			detail::SiBaseType value = detail::NumAbs(static_cast<detail::SiBaseType>(num));
			if (value == 0.0)
				return str::SiScale{ .bounds = (num != 0) };

			/* find the index of the first scale, for which the value is >= its lower bound */
			size_t typeIndex = (binarySystem ? 1 : 0), indexToUse = detail::SiCenterValue;
			if (value >= 1.0) while (indexToUse + 1 < detail::SiNumScales && value >= detail::SiEntries[indexToUse + 1].magnitude[typeIndex])
				++indexToUse;
			else while (indexToUse > 0 && value < 1.0 / detail::SiEntries[indexToUse].magnitude[0])
				--indexToUse;

			/* check if its a negative scale, in which case the decimal system will always be used */
			if (indexToUse < detail::SiCenterValue)
				typeIndex = 0;

			/* check if the value is too small to even reach the first scale, when rounded to the precision */
			detail::SiBaseType magnitude = detail::SiEntries[indexToUse].magnitude[typeIndex];
			detail::SiBaseType scaled = (indexToUse < detail::SiCenterValue ? (value * magnitude) : (value / magnitude));
			if (scaled < 1.0) {
				if (!detail::RoundingReachesNext(scaled, precision, 1.0))
					return str::SiScale{ .bounds = true };
			}

			/* check if the value, rounded to the precision, reaches the next scale, or is larger than the upper limit */
			else if (detail::RoundingReachesNext(scaled, precision, static_cast<detail::SiBaseType>(detail::SiScaleStep[typeIndex]))) {
				if (indexToUse >= detail::SiNumScales - 1)
					return str::SiScale{ .bounds = true };
				++indexToUse;
			}

			/* setup the prefix type */
			if (indexToUse == detail::SiCenterValue)
				return str::SiScale{};
			const detail::SiPrefixEntry& siEntry = detail::SiEntries[indexToUse];
			str::SiScale out = { .prefix = { 1, (asciiOnly ? siEntry.ascii : siEntry.unicode)[typeIndex] }, .magnitude = siEntry.magnitude[typeIndex], .positive = (indexToUse >= detail::SiCenterValue) };
			if (binarySystem && out.positive)
				out.prefix.push_back(detail::SiPrefixBinaryIndicator);
			return out;
		}

		template <class Type>
		constexpr str::SiScaleType<Type> ApplySiScale(const Type& num, const str::SiScale& scale) {
			using OType = str::SiScaleType<Type>;

			/* check if there is a bounds error, in which case the value will be printed as-is */
			if (scale.bounds)
				return static_cast<OType>(num);

			/* compute the scaled value and ensure it is at least within the scale (lower scale would have been been rounded up) */
			detail::SiBaseType value = (scale.positive ? (static_cast<detail::SiBaseType>(num) / scale.magnitude) : (static_cast<detail::SiBaseType>(num) * scale.magnitude));
			if (value != 0 && detail::NumAbs(value) < 1.0)
				return static_cast<OType>(value < 0 ? -1.0 : 1.0);
			return static_cast<OType>(value);
		}

		template <class ChType, class Type>
		str::ParsedNum ParseSiNumber(const std::basic_string_view<ChType>& source, Type& num, const str::ArgsParse& numArgs, str::SiScaleMode mode, bool positive) {
			/* try to parse the number as its native type */
			auto [consumed, result] = str::ParseNumTo(source, num, numArgs);
			if (result != str::NumResult::valid && result != str::NumResult::range)
				return str::ParsedNum{ consumed, result };

			/* check if a scale exists and parse it */
			detail::ParsedSiScale siScale = detail::ParseSiScale<ChType>(source.substr(consumed), mode, positive);
			consumed += siScale.consumed;
			size_t typeIndex = (siScale.binary ? 1 : 0);

			/* no need to apply a result on range-errors, empty exponents, or zero values */
			if (result == str::NumResult::range || siScale.exponent == 0 || num == 0)
				return str::ParsedNum{ consumed, result };

			/* handle the type if its a float */
			if constexpr (str::IsFloat<Type>) {
				/* check if the value is not finite, in which case the scale does not need to be applied */
				if (!std::isfinite(num))
					return str::ParsedNum{ consumed, result };

				/* apply the scale and check if the value has not overflown/underflown */
				num = static_cast<Type>(siScale.exponent < 0 ? num / siScale.magnitude : num * siScale.magnitude);
				if (!std::isfinite(num) || num == 0)
					return str::ParsedNum{ consumed, str::NumResult::range };
			}

			else {
				using CType = std::conditional_t<(sizeof(intptr_t) > sizeof(Type)), intptr_t, Type>;
				CType step = static_cast<CType>(detail::SiScaleStep[typeIndex]);
				CType lLimit = static_cast<CType>(std::numeric_limits<Type>::min()) / step, uLimit = static_cast<CType>(std::numeric_limits<Type>::max()) / step;

				/* for integers, apply the scale manually, and check if the integer could overflow/underflow
				*	(underflow only, if it becomes zero; otherwise the division is lossy) */
				while (siScale.exponent != 0) {
					if (siScale.exponent < 0) {
						num = static_cast<Type>(static_cast<CType>(num) / step);
						siScale.exponent += detail::SiExpDelta[typeIndex];
						if (num == 0)
							return str::ParsedNum{ consumed, str::NumResult::range };
					}
					else {
						if (num < lLimit || num > uLimit)
							return str::ParsedNum{ consumed, str::NumResult::range };
						num = static_cast<Type>(static_cast<CType>(num) * step);
						siScale.exponent -= detail::SiExpDelta[typeIndex];
					}
				}
			}
			return str::ParsedNum{ consumed, result };
		}
	}

	/* to be used for si-value arguments (rounded to the precision-number of digits) */
	struct ArgsSiMake {
		size_t precision = str::SiDefPrecision;
		bool asciiOnly = false;
		bool binarySystem = false;
	};
	struct ArgsSiParse {
		size_t radix = 10;
		str::PrefixMode prefix = str::PrefixMode::none;
		str::SiScaleMode scale = str::SiScaleMode::decimal;
		bool onlyPositive = false;
	};
	struct ArgsSiValue {
		size_t precision = str::SiDefPrecision;
		bool asciiOnly = false;
		bool binarySystem = false;
		bool fillDigits = false;
	};

	/* match the number to the corresponding si-scale type, such that the value is less than 1 of the next scale (supported
	*	units: Q, R, Y, Z, E, P, T, G, M, k, m, u, n, p, f, a, z, y, r, q; if ascii-only, 'u' is used for micro, instead of
	*	U+00b5; if binary-system, use [2^10, 2^20, ...] all > 1, otherwise use normal scale [10^-3, ..., 10^3, 10^6, ...]) */
	constexpr str::SiScale SiMakeScale(const str::IsNumber auto& num, str::ArgsSiMake args = {}) {
		using NumType = std::remove_cvref_t<decltype(num)>;
		size_t precision = std::clamp<size_t>(args.precision, str::SiMinPrecision, str::SiMaxPrecision);
		return detail::GetSiScale<NumType>(num, args.asciiOnly, args.binarySystem, precision);
	}

	/* compute the final float value to be printed for the selected si-scale (adjusted to be properly rounded) */
	template <str::IsNumber Type>
	constexpr str::SiScaleType<Type> SiApplyScale(const Type& num, const str::SiScale& scale) {
		return detail::ApplySiScale<Type>(num, scale);
	}

	/* parse the next number using str::ParseNumTo and respect and apply the corresponding si-scale (integers, which
	*	are written as floats, will be parsed as a floating type and converted to the destination type; use only-positive
	*	for values, which should not be scaled below 1 - i.e. locked into kilo/mega/giga/...) */
	template <str::IsNumber Type>
	constexpr str::ParsedNum SiParseNumTo(const str::IsStr auto& source, Type& num, str::ArgsSiParse args = {}) {
		using ChType = str::StringChar<decltype(source)>;
		std::basic_string_view<ChType> view{ source };
		str::ArgsParse numArgs{ .radix = args.radix, .prefix = args.prefix };

		/* try to parse the number as its native type */
		auto [consumed, result] = detail::ParseSiNumber<ChType, Type>(view, num, numArgs, args.scale, args.onlyPositive);

		/* check if the value should also be parsed as the floating type, in case its
		*	a fractional value or has an exponent (independent of a scale being found) */
		if (str::IsInteger<Type> && consumed < view.size()) do {
			detail::SiBaseType value{};
			auto [_consumed, _result] = detail::ParseSiNumber<ChType, detail::SiBaseType>(view, value, numArgs, args.scale, args.onlyPositive);

			/* check if more of the string was parsed, in which case this value needs to be applied */
			if (_consumed <= consumed)
				break;
			if (_result != str::NumResult::valid && _result != str::NumResult::range) {
				if (result != str::NumResult::valid && result != str::NumResult::range)
					consumed = _consumed;
				break;
			}
			consumed = _consumed, result = _result;
			if (_result == str::NumResult::range) {
				if (value == 0 || (value < 0 && !std::is_signed_v<Type>))
					num = 0;
				else
					num = static_cast<Type>(value < 0 ? -1 : 1);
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
				num = static_cast<Type>(value < 0 ? -1 : 1);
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
		str::SiScaleType<NumType> value = detail::ApplySiScale<NumType>(num, scale);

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
