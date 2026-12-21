/* SPDX-License-Identifier: BSD-3-Clause */
/* Copyright (c) 2024-2026 Bjoern Boss Henrichsen */
#pragma once

#include "../common/str-common.h"
#include "../coding/str-coding.h"
#include "str-numcommon.h"
#include "str-largeint.h"
#include "str-integer.h"

/*
*	Coding-Rules:
*	 - decoding using str::GetAscii<str::CodeError::nothing>, any invalid decodings will simply abort the parsing up to that point
*	 - encoding using str::CodepointTo<str::CodeError::nothing>/str::FastcodeAllTo<str::CodeError::nothing>
*		(character set is so small and essential that every codepage should support it)
*
*	Float formatting allows for safe round-trips:
*		str::ParseNum(str::Float(x)) will always be x (for given precision)
*/
namespace str {
	/*
	*	format:  fixed: 100.00; scientific: 1.0000e+02
	*	digits:  full: 100.000; short: 100
	*	tail:    int: 100; dot: 100.; frac; 100.0
	*
	*	general: fixed or scientific, depending on precision and magnitude of number
	*/
	enum class FloatStyle : uint8_t {
		fixedFullInt,
		fixedFullDot,
		fixedFullFrac,
		fixedShortInt,
		fixedShortDot,
		fixedShortFrac,
		scientificFullInt,
		scientificFullDot,
		scientificFullFrac,
		scientificShortInt,
		scientificShortDot,
		scientificShortFrac,
		generalFullInt,
		generalFullDot,
		generalFullFrac,
		generalShortInt,
		generalShortDot,
		generalShortFrac,

		/* common mappings */
		general = generalShortInt,
		scientific = scientificFullInt,
		fixed = fixedFullInt
	};

	/* use the shortest precision, which selects the smallest number of digits, which still parse back to the identical value */
	static constexpr size_t ShortestPrecision = std::numeric_limits<size_t>::max();

	/* largest precision allowed for operations (clamped upper limit) */
	static constexpr size_t MaxPrecision = size_t(std::numeric_limits<intptr_t>::max() / 16);

	/* to be used for number arguments (if significance is set, the precision encodes number of significant digits to produce) */
	struct ArgsFloat {
		size_t precision = str::ShortestPrecision;
		size_t radix = 10;
		str::FloatStyle fltStyle = str::FloatStyle::general;
		str::NumStyle numStyle = str::NumStyle::lower;
		bool significance = false;
	};

	namespace detail {
		enum class DigitsMode : uint8_t {
			shortest,
			provided,
			afterPoint
		};
		enum class FloatTail : uint8_t {
			integer,
			dot,
			fraction
		};
		struct FloatFormat {
			uint32_t radix = 0;
			detail::FloatTail tail = detail::FloatTail::fraction;
			detail::DigitsMode mode = detail::DigitsMode::provided;
			bool fullDigits = false;
			bool scientific = false;
			bool general = false;
			bool significance = false;
			bool upperCase = false;
			bool prefix = false;
			bool hexFloat = false;
		};

		/* check the type requirements (to ensure the type meets the libraries expectations) */
		template <class Type>
		constexpr bool CheckFloatRequirements() {
			using Limits = std::numeric_limits<Type>;
			static_assert(Limits::digits <= 64, "Type must have mantissa smaller than/equal to 64-bit");
			static_assert(Limits::radix == 2, "Type must use exponent-base two");
			static_assert(Limits::min_exponent >= -detail::LargeIntSafeExponentLimit, "Type must have an exponent safe to be handled by large integers");
			static_assert(Limits::max_exponent <= detail::LargeIntSafeExponentLimit, "Type must have an exponent safe to be handled by large integers");
			static_assert(sizeof(int) >= sizeof(int32_t), "Large integer requires the integer type to be at least 32-bit");
			return true;
		}

		/* own definition to be constexpr */
		template <class Type>
		inline constexpr Type NumAbs(Type v) {
			return (v < 0 ? -v : v);
		}

		inline constexpr bool RoundToNearestRoundUp(bool oddMantissa, bool roundingBit, bool tailZero) {
			/* check if the value should be rounded (based on rounding towards nearest even) */
			return roundingBit && (!tailZero || oddMantissa);
		}

		/* smallest exponent in scientific notation, for which the general style will still use the fixed notation */
		static constexpr int32_t GeneralMinFixedExponent = -4;

		/* number of data-packages of the initially parsed mantissa, before determining if more is necessary
		*	(small; dynamic; must exceed the extracted mantissa and tail by one data-package) */
		static constexpr uint32_t ParseFloatSmallUnits = 6;

		/* number of digits buffered while printing floats (largest number of digits necessary for
		*	the shortest string, for radix 2 and one additional chunk of remaining cached digits) */
		template <class Type>
		static constexpr size_t PrintFloatDigits = detail::PackBits + std::numeric_limits<Type>::digits;

		/* number of data-packages of the large integers used to print floats (small; large; dynamic) */
		static constexpr uint32_t PrintFloatSmallUnits = 10;
		static constexpr uint32_t PrintFloatLargeUnits = 48;

		/* to differentiate nan/inf from normal numbers */
		static constexpr uint32_t MaxRadixBeforeSpecialChar = std::min<uint32_t>(
			std::max<uint32_t>({ detail::AsciiDigitMap[U'i'], detail::AsciiDigitMap[U'n'], detail::AsciiDigitMap[U'f'] }),
			std::max<uint32_t>({ detail::AsciiDigitMap[U'n'], detail::AsciiDigitMap[U'a'], detail::AsciiDigitMap[U'n'] })
		);

		struct ParsedMantissa {
			intptr_t baseShift = 0;
			size_t unused = 0;
			size_t consumed = 0;
			bool tailIsNull = false;
			bool valid = false;
		};
		struct TransformedFloat {
			uint64_t mantissa = 0;
			int64_t exponent = 0;
			uint32_t tail = 0;
			bool tailIsNull = false;
		};
		template <class ChType>
		constexpr std::pair<size_t, bool> ParseNonFinite(const std::basic_string_view<ChType>& view, size_t radix, str::Decoded dec) {
			size_t consumed = 0;

			/* check if a special character is required */
			if (radix > detail::MaxRadixBeforeSpecialChar) {
				if (dec.cp != U'#')
					return{ 0, false };
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(consumed += dec.consumed));
			}

			/* check if it could be a nan or inf */
			bool nan = false;
			if (dec.cp == U'n' || dec.cp == U'N')
				nan = true;
			else if (dec.cp != U'i' && dec.cp != U'I')
				return{ 0, false };

			/* fetch and validate the remaining characters for the three lettered short versions */
			const char32_t* mask = U"nfanNFAN";
			for (size_t i = 0; i < 2; ++i) {
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(consumed += dec.consumed));
				if (dec.cp != mask[i + (nan ? 2 : 0)] && dec.cp != mask[i + (nan ? 2 : 0) + 4])
					return{ 0, false };
			}
			consumed += dec.consumed;

			/* check if the nan is followed by a complete payload of the form: \([0-9a-zA-Z_]*\) */
			size_t extended = consumed;
			dec = str::GetAscii<str::CodeError::nothing>(view.substr(extended));
			if (nan) {
				if (dec.cp == U'(') {
					do {
						dec = str::GetAscii<str::CodeError::nothing>(view.substr(extended += dec.consumed));
					} while (dec.cp != str::Invalid && (detail::AsciiDigitMap[dec.cp] != 0xff || dec.cp == U'_'));
					if (dec.cp == U')')
						consumed = extended + dec.consumed;
				}
				return { consumed, nan };
			}

			/* check if the inf is written out as complete 'infinity' */
			const char32_t* tail = U"inityINITY";
			for (size_t i = 0; i < 5; ++i) {
				if (dec.cp != tail[i] && dec.cp != tail[i + 5])
					return { consumed, nan };
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(extended += dec.consumed));
			}
			return { extended, nan };
		}
		template <class ChType, size_t Units>
		constexpr detail::ParsedMantissa ParseMantissa(const std::basic_string_view<ChType>& view, size_t radix, str::Decoded& dec, detail::LargeInt<Units>& mantissa, size_t limit) {
			uint64_t lastScale = std::numeric_limits<uint64_t>::max() / radix, lastDigit = std::numeric_limits<uint64_t>::max() % radix, initial = 0;
			bool filled = false, fraction = false, continuation = (mantissa.size > 0);
			detail::PackType chunk = 0, scale = 0;
			detail::ParsedMantissa out{ .tailIsNull = true };

			/* check if the mantissa has already been parsed, in which case this is only a continuation, which does not
			*	need to validate the mantissa and will just append to the large value (base-shift can just be viewed as
			*	a delta how the mantissa-end moves, as it is only extended, which is equivalent to the fractional shift) */
			if (continuation)
				scale = 1, fraction = true;

			/* parse the entire mantissa (integer component and fractional part) */
			while (dec.cp != str::Invalid) {
				size_t digit = 0;

				/* extract the digit or check if its the dot */
				if ((digit = detail::AsciiDigitMap[dec.cp]) >= radix) {
					if (!continuation && (dec.cp != U'.' || fraction))
						break;
					fraction = true;
				}
				else do {
					/* mark the result as valid as it contains at least one digit */
					out.valid = true;

					/* check if the digit fits into the initial value without an overflow */
					if (scale == 0 && (initial < lastScale || (initial == lastScale && digit <= lastDigit))) {
						initial = radix * initial + digit;
						out.baseShift -= (fraction ? 1 : 0);
						break;
					}

					/* check if the mantissa has been filled, in which case the tail is only scanned for being non-null */
					if (filled) {
						if (digit != 0)
							out.tailIsNull = false;
						out.baseShift += (fraction ? 0 : 1);
						break;
					}
					out.baseShift -= (fraction ? 1 : 0);

					/* check if this is the step from initial-value to the large mantissa and set it up */
					if (scale == 0) {
						mantissa = detail::LargeLoad<Units>(initial, Units);
						chunk = 0, scale = 1;
					}

					/* update the chunk and check if it needs to be flushed */
					chunk = chunk * detail::PackType(radix) + detail::PackType(digit);
					if ((scale *= detail::PackType(radix)) < detail::MagnitudeIn32Bit[radix])
						break;
					detail::LargeMulAdd<Units>(mantissa, scale, chunk);
					chunk = 0, scale = 1;

					/* check if the mantissa is now completely full, in which case all further digits
					*	are part of the tail (store the index of the first character of the tail) */
					if (size_t(mantissa.nulls) + mantissa.size < limit)
						break;
					out.unused = out.consumed + dec.consumed;
					filled = true;
				} while (false);

				/* decode the next character */
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(out.consumed += dec.consumed));
			}

			/* flush the remaining state into the mantissa */
			if (scale == 0 && initial != 0)
				mantissa = detail::LargeLoad<Units>(initial, Units);
			else if (scale > 1)
				detail::LargeMulAdd<Units>(mantissa, scale, chunk);
			return out;
		}
		template <class ChType>
		constexpr std::tuple<size_t, int64_t, int8_t> ParseExponent(const std::basic_string_view<ChType>& view, size_t radix, str::Decoded& dec, bool hexFloat) {
			size_t totalConsumed = dec.consumed;

			/* check if the indicator is present */
			if (hexFloat ? (dec.cp != U'p' && dec.cp != U'P') : (dec.cp != U'e' && dec.cp != U'E' && dec.cp != U'^'))
				return { size_t(0), int64_t(0), int8_t(0) };
			dec = str::GetAscii<str::CodeError::nothing>(view.substr(totalConsumed));

			/* extract a potential sign of the exponent */
			bool negative = false;
			if (dec.cp == U'+' || dec.cp == U'-') {
				negative = (dec.cp == U'-');
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(totalConsumed += dec.consumed));
			}

			/* parse the exponent and check if an invalid exponent has been encountered, in which case the entire exponent is not parsed */
			auto [value, consumed, overflow] = detail::ParseRawInteger<int64_t, ChType>(view.substr(totalConsumed), radix, dec, negative);
			if (consumed == 0)
				return { size_t(0), int64_t(0), int8_t(0) };
			return { totalConsumed + consumed, value, int8_t(overflow ? (negative ? -1 : 1) : 0) };
		}
		template <size_t Units>
		constexpr detail::TransformedFloat TransformFloat(const detail::LargeInt<Units>& mantissa, int64_t exponent, size_t radix, size_t bitsRequired, bool tailIsNull, std::pair<detail::LargeInt<Units>, uint32_t>* remainder) {
			static_assert(sizeof(detail::TransformedFloat::mantissa) * 8 >= detail::PackBits, "Mantissa must fit at least one pack");
			static_assert(sizeof(detail::TransformedFloat::tail) * 8 == detail::PackBits, "Tail must fit at exactly one pack");
			detail::TransformedFloat out{};

			/* compute the current number of bits in the mantissa and check if the radix is a power of two, in which case no divisions need to be performed */
			int64_t bitsProvided = int64_t(mantissa.nulls + mantissa.size - 1) * detail::PackBits + std::bit_width(mantissa.data[mantissa.size - 1]);
			bool powerOfTwo = ((radix & (radix - 1)) == 0);

			/* compute the binary exponent of the number and scale the numerator and denominator accordingly, to compute the final bits (exponent
			*	is guaranteed to fit into an integer; not necessary for powers of two, as the bits of the mantissa are already the final bits) */
			detail::LargeInt<Units> numerator = mantissa, denominator = detail::LargeLoad<Units>(1, mantissa.capacity);
			out.exponent = int64_t(std::ceil(double(exponent) * detail::LogBase2[radix])) + bitsProvided;
			if (!powerOfTwo) {
				if (out.exponent < 0)
					numerator = detail::LargePow<Units>(numerator, 2, uint32_t(-out.exponent));
				else if (out.exponent > 0)
					denominator = detail::LargePow<Units>(denominator, 2, uint32_t(out.exponent));
				if (exponent > 0)
					numerator = detail::LargePow<Units>(numerator, uint32_t(radix), uint32_t(exponent));
				else if (exponent < 0)
					denominator = detail::LargePow<Units>(denominator, uint32_t(radix), uint32_t(-exponent));
			}
			size_t totalShifts = (out.exponent < 0 ? size_t(-out.exponent) : 0);

			/* loop until the required number of mantissa-bits have been extracted (mantissa itself plus one pack for tail rounding precision) */
			size_t bitsMissing = bitsRequired, bitsTail = 0, magnitude = (powerOfTwo ? size_t(detail::LargeMagnitude<Units>(numerator)) : 0);
			while (true) {
				/* extract the next pack of bits by shifting/dividing */
				detail::LargeShiftOnce<Units>(numerator);
				uint64_t temp = (powerOfTwo ? detail::LargePopTop<Units>(numerator, uint32_t(magnitude)) : detail::LargeDiv<Units>(numerator, denominator));
				size_t bitsCount = detail::PackBits;
				totalShifts += detail::PackBits;

				/* check if this is the initial number, in which case the bits depend on the actual extracted value, and
				*	the exponent might need to be updated to match the actual bits again (due to division imprecisions) */
				if (bitsMissing == bitsRequired) {
					size_t actual = size_t(std::bit_width(temp));
					if (!powerOfTwo)
						out.exponent -= int64_t(bitsCount - actual);
					bitsCount = actual;
				}

				/* check if this is the tail package, which is appended to the bits already written to the tail */
				else if (bitsMissing == 0) {
					out.tail |= uint32_t(temp >> bitsTail);
					out.tailIsNull = (bitsTail == 0 || uint32_t(temp << (detail::PackBits - bitsTail)) == 0);
					break;
				}

				/* write the bits to the mantissa and the remainder into the tail */
				if (bitsCount <= bitsMissing) {
					bitsMissing -= bitsCount;
					out.mantissa |= temp << bitsMissing;
				}
				else {
					bitsTail = (bitsCount - bitsMissing), bitsMissing = 0;
					out.mantissa |= temp >> bitsTail;
					out.tail = (bitsTail > 0 ? uint32_t(temp << (std::numeric_limits<uint32_t>::digits - bitsTail)) : 0);
				}
			}

			/* patch the exponent to be updated to the already read mantissa, and update the tail-remainder flag */
			out.exponent -= int64_t(bitsRequired);
			out.tailIsNull = (out.tailIsNull && tailIsNull && numerator.size == 0);

			/* check if the remainder should be preserved and re-align it to the package boundary, which implicitly turns it
			*	into the fraction (remainder / magnitude), which describes the normalized distance between the actual mantissa
			*	to the next bit-extraction boundary (the magnitude is the number of data-packages of the up-aligned fraction) */
			if (remainder != nullptr) {
				remainder->first = detail::LargePow<Units>(numerator, 2, uint32_t(detail::PackBits - (totalShifts % detail::PackBits)));
				remainder->second = uint32_t(totalShifts / detail::PackBits) + 1;
			}
			return out;
		}
		template <class Type>
		constexpr std::pair<Type, int8_t> ConstructFloat(uint64_t mantissa, int64_t exponent, uint32_t tail, bool tailIsNull) {
			bool roundingBit = ((tail >> 31) != 0);
			if ((tail << 1) != 0)
				tailIsNull = false;

			/* check if bits of the mantissa need to be dropped into the tail, as the mantissa either
			*	contains too many bits, or the value is subnormal and can therefore hold fewer bits */
			int64_t bits = std::bit_width(mantissa);
			int64_t dropped = (bits - std::numeric_limits<Type>::digits) + std::max<int64_t>(0, std::numeric_limits<Type>::min_exponent - (exponent + bits));
			if (dropped > 0) {
				if (dropped > 64)
					roundingBit = false, tailIsNull = false;
				else {
					if (roundingBit || (dropped > 1 && (mantissa << (65 - dropped)) != 0))
						tailIsNull = false;
					roundingBit = ((mantissa >> (dropped - 1)) & 0x01) != 0;
				}
				mantissa = (dropped >= 64 ? 0 : (mantissa >> dropped));
				exponent += dropped;
			}

			/* check if the mantissa needs to be rounded up and update it and the exponent accordingly */
			if (detail::RoundToNearestRoundUp((mantissa & 0x01) != 0, roundingBit, tailIsNull)) {
				if (mantissa == std::numeric_limits<uint64_t>::max()) {
					mantissa >>= 1;
					++exponent;
				}
				++mantissa;
			}

			/* validate the exponent constraints (by std::ldexp) */
			if (exponent < std::numeric_limits<int>::min() || exponent > std::numeric_limits<int>::max())
				return { Type(), int8_t(exponent < 0 ? -1 : 1) };

			/* construct the final value and check if an overflow/underflow occurred (cannot be determined
			*	by the exponent of the string, as a large mantissa can exceed the range of the type by itself) */
			errno = 0;
			Type value = std::ldexp(Type(mantissa), int(exponent));
			if (errno == ERANGE || value == 0.0 || !std::isfinite(value))
				return { Type(), int8_t(exponent < 0 ? -1 : 1) };
			return { value, int8_t(0) };
		}
		template <class Type, class ChType>
		constexpr str::ParsedNum ParseFloat(Type& num, const std::basic_string_view<ChType>& view, size_t radix, bool negative, bool hexFloat) {
			using Limits = std::numeric_limits<Type>;
			static_assert((detail::ParseFloatSmallUnits - 2) * detail::PackBits >= size_t(Limits::digits) + 2 * detail::PackBits, "Mantissa must at least contain one more data-package than the tail");
			static_assert(detail::CheckFloatRequirements<Type>());
			size_t totalConsumed = 0;
			int8_t range = 0;

			/* check if the value is an inf/nan number (ignore any errors as the characters may otherwise just be parsed as normal numbers) */
			str::Decoded dec = str::GetAscii<str::CodeError::nothing>(view);
			if (const auto [consumed, nan] = detail::ParseNonFinite<ChType>(view, radix, dec); consumed > 0) {
				Type value = (nan ? (Limits::has_quiet_NaN ? Limits::quiet_NaN() : Limits::signaling_NaN()) : Limits::infinity());
				num = (negative ? -value : value);
				return str::ParsedNum{ consumed, str::NumResult::valid };
			}

			/* parse the mantissa and check if an error occurred (radix will already be 16 for hex-floats; one spare data-package,
			*	as the transformation must be able to scale the mantissa, without dropping its lowest data-package) */
			detail::LargeInt<detail::ParseFloatSmallUnits> mantissa{};
			detail::ParsedMantissa parsedMantissa = detail::ParseMantissa<ChType, detail::ParseFloatSmallUnits>(view, radix, dec, mantissa, detail::ParseFloatSmallUnits - 1);
			if (!parsedMantissa.valid) {
				num = (negative ? -Type(0) : Type(0));
				return str::ParsedNum{ totalConsumed + parsedMantissa.consumed, str::NumResult::invalid };
			}
			else
				totalConsumed += parsedMantissa.consumed;

			/* parse the exponent (will only consume characters, if its well formed) */
			int64_t exponent = 0;
			if (const auto [consumed, eValue, eRange] = detail::ParseExponent<ChType>(view.substr(totalConsumed), (hexFloat ? 10 : radix), dec, hexFloat); consumed > 0)
				totalConsumed += consumed, range = eRange, exponent = eValue;

			/* check if the mantissa is zero, in which case the result can just be returned */
			if (mantissa.size == 0) {
				num = (negative ? -Type(0) : Type(0));
				return str::ParsedNum{ totalConsumed, str::NumResult::valid };
			}

			/* validate the overall range constraints of the value before creating it */
			if (range == 0) do {
				/* apply the shift to the exponent, based on the mantissa shift, and check if a range-error occurred */
				if (parsedMantissa.baseShift != 0) {
					int64_t shift = (hexFloat ? parsedMantissa.baseShift * 4 : parsedMantissa.baseShift);
					if (shift < 0 ? (exponent < std::numeric_limits<int64_t>::min() - shift) : (exponent > std::numeric_limits<int64_t>::max() - shift)) {
						range = (shift < 0 ? -1 : 1);
						break;
					}
					exponent += shift;
				}

				/* validate the range of the exponent (i.e. it is safe to be handled) */
				if (detail::NumAbs(double(exponent) * detail::LogBase2[radix]) > detail::LargeIntSafeExponentLimit) {
					range = (exponent < 0 ? -1 : 1);
					break;
				}

				/* try to transform the parsed state into a binary representation */
				detail::TransformedFloat transformed = detail::TransformFloat<detail::ParseFloatSmallUnits>(mantissa, exponent, (hexFloat ? 2 : radix), size_t(Limits::digits), parsedMantissa.tailIsNull, nullptr);
				do {
					/* check if the radix is a power of two, in which case the result is always precise */
					if (hexFloat || (radix & (radix - 1)) == 0)
						break;

					/* helper to compute the number of data-packages, for which the transformation is exact (two more data-packs for the partial packs and as scratch-pad) */
					const auto getPackageCount = [](size_t mPacks, int64_t exp, size_t r) -> size_t {
						return size_t(detail::NumAbs(double(exp) * detail::LogBase2[r]) / detail::PackBits) + mPacks + 2;
					};

					/* check if no information of the mantissa were discarded and the entire integer was
					*	large enough to hold the entire transformation, in which case the result is exact */
					if (parsedMantissa.tailIsNull && getPackageCount(mantissa.size, exponent, radix) <= mantissa.capacity)
						break;

					/* check if the bits below the rounding-bit are neither all null nor all set, in which case the result
					*	is precise enough (the error term is far enough down that it cannot affect the rounding result) */
					constexpr uint32_t tailMask = (std::numeric_limits<uint32_t>::max() >> 1);
					if (uint32_t rest = (transformed.tail & tailMask); rest != 0 && rest != tailMask)
						break;

					/* check if the value lies outside of the range of the type, in which case it will be a range-error, no matter the precision */
					int64_t topBit = transformed.exponent + Limits::digits;
					if (topBit > Limits::max_exponent + 1 || topBit < Limits::min_exponent - Limits::digits - 1)
						break;

					/* compute the number of bits to hold all digits of the mantissa, limited by the largest mantissa, which can still affect the
					*	rounding of the type (for even radix, longest center of two floats, otherwise mantissa must only exceed the largest exponent
					*	and the extracted bits to decide center correctly; two more data-packs for the partial packs and as scratch-pad) */
					bool oddRadix = ((radix & 0x01) != 0);
					double fullMantissa = std::min<double>(double(parsedMantissa.consumed) * detail::LogBase2[radix], oddRadix ?
						std::max<double>(Limits::max_exponent, Limits::digits + 3 * detail::PackBits) :
						((Limits::digits + 1 - Limits::min_exponent) * detail::LogBase2[radix] + Limits::min_exponent));
					size_t fullPackages = size_t(fullMantissa / detail::PackBits) + 2;

					/* setup the new larger mantissa and parse the remainder of the characters into it */
					detail::LargeInt<0> large = detail::LargeLoad<0>(mantissa, uint32_t(fullPackages));
					if (parsedMantissa.unused > 0) {
						std::basic_string_view<ChType> unused = view.substr(parsedMantissa.unused, parsedMantissa.consumed - parsedMantissa.unused);
						dec = str::GetAscii<str::CodeError::nothing>(unused);
						detail::ParsedMantissa continued = detail::ParseMantissa<ChType, 0>(unused, radix, dec, large, fullPackages);
						parsedMantissa.unused += continued.unused;
						parsedMantissa.tailIsNull = continued.tailIsNull;
						exponent += continued.baseShift;
					}

					/* transform the value again, using the number of data-packages, which extracts all necessary information for correct rounding and
					*	check if any digits remain, which may be relevant for rounding (only for odd radixes, which contain a fractional component) */
					large = detail::LargeLoad<0>(large, uint32_t(getPackageCount(large.nulls + large.size, exponent, radix)));
					transformed = detail::TransformFloat<0>(large, exponent, radix, size_t(Limits::digits), parsedMantissa.tailIsNull, nullptr);
					if (parsedMantissa.tailIsNull || !oddRadix || exponent >= 0)
						break;

					/* create the current and the next-closest value and check if they round identically, in which case the tail cannot affect them anymore */
					std::pair<detail::LargeInt<0>, uint32_t> remainder{};
					std::pair<Type, int8_t> lValue = detail::ConstructFloat<Type>(transformed.mantissa, transformed.exponent, transformed.tail, transformed.tailIsNull);
					detail::LargeMulAdd<0>(large, 1, 1);
					detail::TransformedFloat upper = detail::TransformFloat<0>(large, exponent, radix, size_t(Limits::digits), true, &remainder);
					if (lValue == detail::ConstructFloat<Type>(upper.mantissa, upper.exponent, upper.tail, upper.tailIsNull))
						break;

					/* the center of the two floats must lie between the two mantissas, in which case the remainder (encodes the distance of the upper mantissa
					*	above the center, as fraction of the last digit of the mantissa) can be used to produce the digits of the center, which the remaining source
					*	digits can be compared to to determine the rounding direction (given the distance to the upper mantissa, the digits are inverted to produce
					*	the source digits; if all digits match, round towards the lower value as the provided string is then less than the center) */
					std::basic_string_view<ChType> tail = view.substr(parsedMantissa.unused, parsedMantissa.consumed - parsedMantissa.unused);
					while (true) {
						detail::PackType chunk = 0, scale = 1;

						/* fill up the chunk with the as many upcoming digits as possible (only focus on digits, skip the fractional point) */
						do {
							dec = str::GetAscii<str::CodeError::nothing>(tail);
							if (dec.cp == str::Invalid)
								break;
							tail = tail.substr(dec.consumed);
							size_t digit = detail::AsciiDigitMap[dec.cp];
							if (digit >= radix)
								continue;
							chunk = chunk * detail::PackType(radix) + detail::PackType(digit);
							scale = scale * detail::PackType(radix);
						} while (scale < detail::MagnitudeIn32Bit[radix]);
						if (scale == 1)
							break;

						/* extract the next digits of the remainder (in the top package), invert them to be the digits of the center,
						*	and check if they diverge from the string, in which case the rounding direction has been identified */
						detail::LargeMulAdd<0>(remainder.first, scale, 0);
						detail::PackType center = scale - 1 - detail::LargePopTop<0>(remainder.first, remainder.second);
						if (chunk == center)
							continue;
						if (chunk > center)
							transformed = upper;
						break;
					}
				} while (false);

				/* construct the final value and check if a valid result has been found */
				const auto [value, fRange] = detail::ConstructFloat<Type>(transformed.mantissa, transformed.exponent, transformed.tail, transformed.tailIsNull);
				if (fRange == 0) {
					num = (negative ? -value : value);
					return str::ParsedNum{ totalConsumed, str::NumResult::valid };
				}
				range = fRange;
			} while (false);

			/* setup the range-error value and return the response */
			Type value = (range < 0 ? Type(0.0) : Limits::infinity());
			num = (negative ? -value : value);
			return str::ParsedNum{ totalConsumed, str::NumResult::range };
		}


		template <class Type, size_t Units>
		struct FloatGenBuffer {
			detail::LargeInt<Units> numerator;
			detail::LargeInt<Units> denominator;
			uint8_t digits[detail::PrintFloatDigits<Type>] = { 0 };
			size_t count = 0;
		};
		constexpr void FlushFloatDigits(auto& sink, char32_t digit, intptr_t count, intptr_t& digitsBeforePoint) {
			/* check if the point will be inserted within this iteration */
			if (digitsBeforePoint >= 0 && digitsBeforePoint < count) {
				str::CodepointTo<str::CodeError::nothing>(sink, digit, size_t(digitsBeforePoint));
				str::CodepointTo<str::CodeError::nothing>(sink, U'.', 1);
				str::CodepointTo<str::CodeError::nothing>(sink, digit, size_t(count - digitsBeforePoint));
			}

			/* insert all digits */
			else
				str::CodepointTo<str::CodeError::nothing>(sink, digit, size_t(count));
			digitsBeforePoint -= count;
		}
		constexpr void PrintHexFloat(auto& sink, intptr_t totalDigits, int32_t flExponent, uint64_t flMantissa, detail::FloatFormat fmt) {
			/* patch the digit count by the first implicit 1 */
			char32_t leading = U'1';
			--totalDigits;

			/* find the topmost bit to be to the right of the point (must exist as the mantissa cannot be null) and check if the value should be rounded up */
			int32_t topBit = std::bit_width(flMantissa) - 1, dropped = int32_t(topBit - totalDigits * 4);
			if (dropped > 0) {
				/* remove the bits to be dropped */
				uint64_t droppedBits = (flMantissa << (64 - dropped));
				flMantissa >>= dropped;
				flExponent += dropped;
				topBit -= dropped;

				/* check if the value should be rounded up and if the rounding will overflow the topmost bit */
				if (detail::RoundToNearestRoundUp((flMantissa & 0x01) != 0, (droppedBits >> 63) != 0, (droppedBits << 1) == 0)) {
					++flMantissa;
					if (((flMantissa >> topBit) & 0x01) == 0)
						leading = U'2';
				}
			}

			/* write out the first implicit digit */
			str::CodepointTo<str::CodeError::nothing>(sink, leading, 1);

			/* adjust the exponent based on the actual position of the point */
			flExponent += topBit;

			/* write the digits out (no need to keep track of last-digits, only of nulls) */
			const char32_t* digitSet = (fmt.upperCase ? detail::DigitUpper : detail::DigitLower);
			intptr_t delayed = 0, digitsBeforePoint = 0;
			for (intptr_t i = 0; i < totalDigits; ++i) {
				topBit -= 4;

				/* extract the next hex-digit */
				uint32_t digit = 0;
				if (topBit >= 0)
					digit = uint32_t(flMantissa >> topBit) & 0x0f;
				else if (topBit > -4)
					digit = uint32_t(flMantissa << -topBit) & 0x0f;

				/* check if the digit should be delayed and otherwise write it out */
				if (digit == 0)
					++delayed;
				else {
					detail::FlushFloatDigits(sink, U'0', delayed, digitsBeforePoint);
					detail::FlushFloatDigits(sink, digitSet[digit], 1, digitsBeforePoint);
					delayed = 0;
				}
			}

			/* check if remaining nulls need to be written out and if a tail needs to be written out */
			if (fmt.fullDigits)
				detail::FlushFloatDigits(sink, U'0', delayed, digitsBeforePoint);
			if (digitsBeforePoint >= 0) {
				if (fmt.tail == detail::FloatTail::fraction)
					detail::FlushFloatDigits(sink, U'0', digitsBeforePoint + 1, digitsBeforePoint);
				else if (fmt.tail == detail::FloatTail::dot)
					str::CodepointTo<str::CodeError::nothing>(sink, U'.', 1);
			}

			/* write the exponent out */
			str::CodepointTo<str::CodeError::nothing>(sink, fmt.upperCase ? U'P' : U'p', 1);
			str::CodepointTo<str::CodeError::nothing>(sink, flExponent < 0 ? U'-' : U'+', 1);
			if (flExponent < 0)
				flExponent = -flExponent;

			/* write the exponent to the sink */
			detail::PrintInteger<uint32_t>(sink, uint32_t(flExponent), 10, 1, false, fmt.upperCase);
		}
		template <class Type, size_t Units>
		constexpr std::pair<int32_t, bool> PrintCountedFloat(auto& sink, detail::FloatGenBuffer<Type, Units>& buffer, size_t totalDigits, int32_t flExponent, detail::FloatFormat fmt) {
			const char32_t* digitSet = (fmt.upperCase ? detail::DigitUpper : detail::DigitLower);

			/* check if scientific mode should be used or if any digits remain to be printed and setup the initial delayed zeros and digits before the point */
			intptr_t generalMaxFixedExponent = totalDigits + 1, delayed = 0;
			if (fmt.mode == detail::DigitsMode::afterPoint) {
				delayed = (flExponent > 0 ? 0 : std::max<intptr_t>(flExponent, -intptr_t(totalDigits)) - 1);

				/* check if less than no digits are used, in which case the rounding digit can be forced to a 0 */
				intptr_t required = intptr_t(totalDigits) + flExponent;
				if (required < 0)
					buffer.digits[0] = 0, buffer.count = 1;
				totalDigits = size_t(std::max<intptr_t>(0, required));
			}
			else {
				if (fmt.general)
					fmt.scientific = (flExponent >= generalMaxFixedExponent || flExponent <= detail::GeneralMinFixedExponent);
				delayed = (fmt.scientific || flExponent > 0 ? 0 : intptr_t(flExponent - 1));
			}
			intptr_t digitsBeforePoint = (fmt.scientific ? 1 : std::max<intptr_t>(1, flExponent));
			size_t digitNext = 0;

			/* produce the given number of digits, while deferring tails of all 0 or all highest-digits, in order to apply the rounding on it */
			uint8_t lastDigit = uint8_t(fmt.radix);
			for (size_t i = 0;; ++i) {
				/* check if the next digits need to be computed */
				if (digitNext >= buffer.count) {
					digitNext = (buffer.count = detail::DigitsIn32Bit[fmt.radix]);

					/* perform the large multiply-division */
					detail::LargeMulAdd<Units>(buffer.numerator, detail::MagnitudeIn32Bit[fmt.radix], 0);
					detail::PackType intDigits = detail::LargeDiv<Units>(buffer.numerator, buffer.denominator);

					/* check if the remaining digits are null, in which case the rounding digit can just be set to zero */
					if (intDigits == 0 && buffer.numerator.size == 0 && delayed < 0) {
						delayed -= (totalDigits - i);
						buffer.digits[--digitNext] = 0;
						break;
					}

					/* extract the digits from the integer */
					while (digitNext > 0) {
						buffer.digits[--digitNext] = uint8_t(intDigits % fmt.radix);
						intDigits /= fmt.radix;
					}
				}

				/* check if this is the last digit in which case it will only be used for rounding */
				if (i >= totalDigits)
					break;
				uint32_t digit = buffer.digits[digitNext++];

				/* check if the current delay needs to be flushed or can be extended */
				if (delayed != 0) {
					uint32_t self = (delayed < 0 ? 0 : fmt.radix - 1);
					if (digit == self) {
						delayed += (digit == 0 ? -1 : 1);
						continue;
					}
					if (lastDigit < fmt.radix)
						detail::FlushFloatDigits(sink, digitSet[lastDigit], 1, digitsBeforePoint);
					detail::FlushFloatDigits(sink, digitSet[self], detail::NumAbs(delayed) - 1, digitsBeforePoint);
					delayed = 0, lastDigit = uint8_t(self);
				}

				/* check if a delay needs to be started */
				if (digit == 0 || digit >= fmt.radix - 1) {
					delayed = (digit == 0 ? -1 : 1);
					continue;
				}

				/* write the last digit out and cache the current digit as next last-digit */
				if (lastDigit < fmt.radix)
					detail::FlushFloatDigits(sink, digitSet[lastDigit], 1, digitsBeforePoint);
				lastDigit = uint8_t(digit);
			}

			/* check if its just a chain of highest-digits, in which case the last-digit will be included into the chain and otherwise
			*	check if its a chain of nulls, in which case the last-digit will not be affected by rounding and can be written out */
			if (delayed > 0 && lastDigit == fmt.radix)
				--lastDigit, --delayed;
			else if (delayed < 0 && lastDigit < fmt.radix)
				detail::FlushFloatDigits(sink, digitSet[lastDigit], 1, digitsBeforePoint);

			/* check if the last digit should be rounded up or down (simple if the last digit is greater than the half) */
			bool roundUp = false, lastIsOdd = (((delayed == 0 ? lastDigit : (delayed > 0 ? fmt.radix - 1 : 0)) & 0x01) != 0);
			uint32_t rounding = buffer.digits[digitNext++];
			if (2 * rounding > fmt.radix)
				roundUp = true;

			/* for exactly 0.5 on even radix, check if the tail is non-zero and if the digit should be rounded */
			else if (2 * rounding == fmt.radix) {
				while (digitNext < buffer.count && buffer.digits[digitNext] == 0)
					++digitNext;
				roundUp = detail::RoundToNearestRoundUp(lastIsOdd, true, (buffer.numerator.size == 0 && digitNext >= buffer.count));
			}

			/* for exactly 0.5 on an odd radix, its an unlimited half-chain, in which case the first differing digit decides */
			else if (2 * rounding + 1 == fmt.radix) {
				while (digitNext < buffer.count && buffer.digits[digitNext] == rounding)
					++digitNext;
				if (digitNext < buffer.count)
					roundUp = (buffer.digits[digitNext] > rounding);

				/* compare the remainder of the tail to 0.5 */
				else {
					detail::LargeMulAdd<Units>(buffer.numerator, 0x02, 0);
					bool tailBit = (detail::LargeDiv<Units>(buffer.numerator, buffer.denominator) != 0);
					roundUp = detail::RoundToNearestRoundUp(lastIsOdd, tailBit, (buffer.numerator.size == 0));
				}
			}

			/* add the delayed non-zero digits and apply the rounding */
			if (delayed >= 0) {
				if (roundUp) {
					/* check for the edge-case of all digits being the highest-digit, in which case the rounding will be carried
					*	out of the digits (can only occur for fixed-style floats with at least one digit on the integer side) */
					if (lastDigit == fmt.radix - 1) {
						++flExponent;
						lastDigit = 0;

						/* check if the rounding moved the exponent across a boundary of the general style, in which case the style is changed (no digits
						*	have been written out yet, as all are delayed; for the shortest digits, only the single new digit remains as significant digit) */
						if (fmt.general && fmt.scientific != (flExponent >= generalMaxFixedExponent || flExponent <= detail::GeneralMinFixedExponent)) {
							fmt.scientific = !fmt.scientific;
							digitsBeforePoint = 1;
							if (!fmt.scientific)
								detail::FlushFloatDigits(sink, digitSet[0], 1 - flExponent, digitsBeforePoint);
						}

						/* check if this is the fixed style, in which case another digit is added before the
						*	point, and the potential count of digits after the point needs to be updated as well */
						else if (!fmt.scientific) {
							++digitsBeforePoint;
							if (fmt.mode == detail::DigitsMode::afterPoint)
								++delayed;
						}
					}

					/* check for the edge-case of the rounding being carried into the leading nulls, in which case the
					*	new digit replaces one of the flipped nulls (unless the digits are relative to the point) */
					else if (delayed == intptr_t(totalDigits) && fmt.mode != detail::DigitsMode::afterPoint)
						--delayed;

					/* write the last value out (increased by one) and update the delayed-count as it now contains all flipped nulls */
					detail::FlushFloatDigits(sink, digitSet[lastDigit + 1], 1, digitsBeforePoint);
					delayed = -delayed;
				}

				/* no rounding needs to be performed, in which case all values can just be flushed */
				else {
					detail::FlushFloatDigits(sink, digitSet[lastDigit], 1, digitsBeforePoint);
					detail::FlushFloatDigits(sink, digitSet[fmt.radix - 1], delayed, digitsBeforePoint);
				}
			}

			/* the last value was part of a chain of nulls, in which case the last digit is only be affected by the rounding */
			else if (roundUp) {
				detail::FlushFloatDigits(sink, digitSet[0], -delayed - 1, digitsBeforePoint);
				detail::FlushFloatDigits(sink, digitSet[1], 1, digitsBeforePoint);
				delayed = 0;
			}

			/* check if remaining nulls need to be written out (as they have either been delayed or are missing to the decimal point) */
			intptr_t nulls = 0;
			if (delayed < 0 && fmt.fullDigits)
				nulls = -delayed;
			if (nulls <= digitsBeforePoint && fmt.tail == detail::FloatTail::fraction)
				nulls = digitsBeforePoint + 1;
			else if (!fmt.scientific && nulls < digitsBeforePoint)
				nulls = digitsBeforePoint;
			detail::FlushFloatDigits(sink, digitSet[0], nulls, digitsBeforePoint);

			/* check if the point has not been written yet, but is required by the tail */
			if (fmt.tail == detail::FloatTail::dot && digitsBeforePoint >= 0)
				str::CodepointTo<str::CodeError::nothing>(sink, U'.', 1);
			return { flExponent, fmt.scientific };
		}
		template <class Type, size_t Units>
		constexpr std::pair<int32_t, bool> PrintShortestFloat(auto& sink, detail::FloatGenBuffer<Type, Units>& buffer, detail::LargeInt<Units>& distance, size_t maxDigits, int32_t rawExponent, uint64_t flMantissa, int32_t flExponent, detail::FloatFormat fmt) {
			using Limits = std::numeric_limits<Type>;

			/* check if the mantissa is sub-normal and therefore requires the rounding and limit bounds to be corrected for it */
			int32_t bitsLost = std::max<int32_t>(0, Limits::min_exponent - Limits::digits - rawExponent);
			bool inclusive = (((flMantissa >> bitsLost) & 0x01) == 0);
			if (bitsLost > 0)
				distance = detail::LargePowTwo<Units>(distance, uint32_t(bitsLost));

			/* check if the value is the lowest value for its exponent, in which case the lower float is only
			*	half the distance away (ensure the distance measures the smaller scale for the lower bound) */
			detail::PackType upperScale = 2;
			if (rawExponent + Limits::digits > Limits::min_exponent && flMantissa == (uint64_t(0x01) << (Limits::digits - 1))) {
				detail::LargeMulAdd<Units>(buffer.numerator, 2, 0);
				detail::LargeMulAdd<Units>(buffer.denominator, 2, 0);
				upperScale = 1;
			}

			/* compute the minimum number of relevant digits for which no shorter (unrounded) digit count could exist */
			size_t minDigits = size_t(std::max<intptr_t>(1, intptr_t((Limits::digits - bitsLost - 1) / detail::LogBase2[fmt.radix])) - 1);

			/* produce the digits and look for the smallest number of digits, for which the value lies between the centers to the neighboring floats */
			size_t produced = 0;
			bool roundUp = false;
			while (true) {
				/* check if more digits need to be produced */
				if (produced >= buffer.count) {
					detail::LargeMulAdd<Units>(buffer.numerator, detail::MagnitudeIn32Bit[fmt.radix], 0);
					detail::PackType intDigits = detail::LargeDiv<Units>(buffer.numerator, buffer.denominator);
					detail::LargeMulAdd<Units>(distance, detail::MagnitudeIn32Bit[fmt.radix], 0);
					buffer.count += detail::DigitsIn32Bit[fmt.radix];
					for (uint32_t i = 1; i <= detail::DigitsIn32Bit[fmt.radix]; ++i, intDigits /= fmt.radix)
						buffer.digits[buffer.count - i] = uint8_t(intDigits % fmt.radix);
				}

				/* consume as many digits as can be kept without checking */
				if (produced < minDigits) {
					produced = std::min<intptr_t>(minDigits, buffer.count);
					if (produced >= buffer.count)
						continue;
				}

				/* setup the set of unconfirmed digits, which need to be tested */
				uint32_t unconfirmed = 0, magnitude = 1;
				for (size_t i = produced; i < buffer.count; ++i) {
					unconfirmed = unconfirmed * fmt.radix + buffer.digits[i];
					magnitude *= fmt.radix;
				}

				/* check which of the produced digits are still required */
				bool complete = false;
				while (magnitude > 1) {
					/* commit the next digit and check if the required number of digits has been produced */
					magnitude /= fmt.radix;
					unconfirmed %= magnitude;
					if ((complete = (++produced >= maxDigits)))
						break;

					/* check if the current candidate falls into the rounding window of its digit and is therefore
					*	the shortest result: unconfirmed + (numerator / denominator) <= distance / (2 * denominator) */
					if ((complete = (detail::LargeScaledCompare<Units>(buffer.denominator, 2 * unconfirmed, buffer.numerator, 2, distance, 1) < (inclusive ? 1 : 0))))
						break;

					/* check if the next larger value falls into the current rounding window and therefore this is the
					*	shortest result: magnitude - (unconfirmed + (numerator / denominator)) <= distance / (2 * denominator) */
					if ((complete = (detail::LargeScaledCompare<Units>(distance, 1, buffer.numerator, upperScale, buffer.denominator, upperScale * (magnitude - unconfirmed)) > (inclusive ? -1 : 0)))) {
						roundUp = true;
						break;
					}
				}

				/* check if the result is still incomplete and more digits are required */
				if (!complete)
					continue;

				/* check if the rounding direction can be decided trivially as the next digit exists and is not 0.5 */
				if (uint32_t next = (produced < buffer.count ? buffer.digits[produced] : fmt.radix); !roundUp && next < fmt.radix && 2 * next != fmt.radix && 2 * next + 1 != fmt.radix)
					roundUp = (2 * next > fmt.radix);

				/* compare the entire tail to half of the last digit */
				else if (!roundUp) {
					int compared = detail::LargeScaledCompare<Units>(buffer.denominator, 2 * unconfirmed, buffer.numerator, 2, buffer.denominator, magnitude);
					roundUp = (compared > 0 || (compared == 0 && (buffer.digits[produced - 1] & 0x01) != 0));
				}
				break;
			}

			/* compute the length of the rounded number */
			size_t rounded = produced;
			if (roundUp) while (rounded > 0 && buffer.digits[rounded - 1] == fmt.radix - 1)
				--rounded;
			else while (rounded > 0 && buffer.digits[rounded - 1] == 0)
				--rounded;

			/* check if the general style is used, in which case the format depends on the
			*	number of produced digits (on the state of the rounded final digit buffer) */
			if (fmt.general) {
				intptr_t length = std::max<intptr_t>(1, rounded), exponent = intptr_t(flExponent) + (roundUp && rounded == 0 ? 1 : 0);

				/* compute the length of the fixed format (produced digits plus optionally dot and leading 0) and of the scientific notation (with exponent-char and sign) */
				intptr_t fixed = (exponent >= length ? exponent : (length + 2 - (exponent > 0 ? 1 : exponent)));
				intptr_t scientific = length + (length > 1 ? 1 : 0) + 4;
				for (uint32_t exp = uint32_t(detail::NumAbs(exponent - 1)) / (fmt.radix * fmt.radix); exp > 0; exp /= fmt.radix)
					++scientific;

				/* use the shorter notation but prefer the fixed style, but ignore any additional tail-style formats */
				fmt.scientific = (scientific < fixed);
			}

			/* check if the rounding should be applied (scientific notation or fixed fractional component) */
			if (fmt.scientific || flExponent < intptr_t(produced)) {
				/* check if a digit needs to be rounded up */
				if (roundUp) {
					if (rounded == 0)
						++flExponent, buffer.digits[rounded++] = 1;
					else
						++buffer.digits[rounded - 1];
				}

				/* compute the new required length and fill the remainder of the required buffer with zeros */
				produced = std::max<intptr_t>({ 1, intptr_t(rounded), (fmt.scientific ? 0 : flExponent) });
				while (rounded < produced)
					buffer.digits[rounded++] = 0;
			}

			/* write all of the zeros out before the actual digits start */
			intptr_t digitsBeforePoint = (fmt.scientific ? 1 : std::max<intptr_t>(1, flExponent));
			const char32_t* digitSet = (fmt.upperCase ? detail::DigitUpper : detail::DigitLower);
			if (!fmt.scientific && flExponent <= 0)
				detail::FlushFloatDigits(sink, digitSet[0], 1 - flExponent, digitsBeforePoint);

			/* write out all of the produced digits */
			for (size_t i = 0; i < produced; ++i)
				detail::FlushFloatDigits(sink, digitSet[buffer.digits[i]], 1, digitsBeforePoint);

			/* check if more digits are required to fill the integer component of a fixed number */
			size_t required = ((fmt.scientific || flExponent <= intptr_t(produced)) ? produced : size_t(flExponent));
			for (size_t next = produced; produced < required; ++next, ++produced) {
				/* check if more digits need to be produced */
				if (next >= buffer.count) {
					detail::LargeMulAdd<Units>(buffer.numerator, detail::MagnitudeIn32Bit[fmt.radix], 0);
					detail::PackType intDigits = detail::LargeDiv<Units>(buffer.numerator, buffer.denominator);
					next = 0, buffer.count = detail::DigitsIn32Bit[fmt.radix];
					for (uint32_t j = 1; j <= detail::DigitsIn32Bit[fmt.radix]; ++j, intDigits /= fmt.radix)
						buffer.digits[buffer.count - j] = uint8_t(intDigits % fmt.radix);
				}

				/* write the next digit out */
				detail::FlushFloatDigits(sink, digitSet[buffer.digits[next]], 1, digitsBeforePoint);
			}

			/* check if any remaining zeros need to be written out and if a trailing dot needs to be added */
			if (digitsBeforePoint > 0 || (digitsBeforePoint == 0 && fmt.tail == detail::FloatTail::fraction))
				detail::FlushFloatDigits(sink, digitSet[0], digitsBeforePoint + (fmt.tail == detail::FloatTail::fraction ? 1 : 0), digitsBeforePoint);
			if (fmt.tail == detail::FloatTail::dot && digitsBeforePoint >= 0)
				str::CodepointTo<str::CodeError::nothing>(sink, U'.', 1);
			return { flExponent, fmt.scientific };
		}
		template <class Type, size_t Units>
		constexpr void PrintNormalFloat(auto& sink, intptr_t totalDigits, int32_t rawExponent, uint64_t flMantissa, detail::FloatFormat fmt, uint32_t capacity) {
			detail::FloatGenBuffer<Type, Units> buffer;

			/* compute the exponent, which can be off by one due to it being computed on the largest potential value, based on the exponent,
			*	but the logarithm might be imprecise (cannot overflow as the value can at most shrink) and lower it by one, as the upcoming
			*	test for the first digits to correct the exponent would otherwise have to perform an additional multiplication */
			int32_t flExponent = int32_t(std::ceil(rawExponent / detail::LogBase2[fmt.radix])) - 1;

			/* setup the numerator and denominator to be used for the digit generation (one of the exponents will be positive) */
			buffer.numerator = detail::LargeLoad<Units>(fmt.mode == detail::DigitsMode::shortest ? 1 : flMantissa, capacity), buffer.denominator = detail::LargeLoad<Units>(1, capacity);
			rawExponent -= std::numeric_limits<Type>::digits;
			if (rawExponent > 0)
				buffer.numerator = detail::LargePow<Units>(buffer.numerator, 2, uint32_t(rawExponent));
			else if (rawExponent < 0)
				buffer.denominator = detail::LargePow<Units>(buffer.denominator, 2, uint32_t(-rawExponent));
			if (flExponent > 0)
				buffer.denominator = detail::LargePow<Units>(buffer.denominator, fmt.radix, uint32_t(flExponent));
			else if (flExponent < 0)
				buffer.numerator = detail::LargePow<Units>(buffer.numerator, fmt.radix, uint32_t(-flExponent));

			/* check if the shortest digits should be used, in which case the numerator only encodes the lowest mantissa
			*	bit and first needs to be scaled by the actual mantissa (distance used for shortest-digit detection) */
			detail::LargeInt<Units> shortDistance;
			if (fmt.mode == detail::DigitsMode::shortest) {
				std::swap(buffer.numerator, shortDistance);
				buffer.numerator = detail::LargeMul<Units>(shortDistance, detail::LargeLoad<Units>(flMantissa, capacity));
			}

			/* produce the first digits to check if the exponent needs to be corrected */
			if (detail::PackType test = detail::LargeDiv<Units>(buffer.numerator, buffer.denominator); test != 0) {
				flExponent += (test >= fmt.radix ? 2 : 1);
				if (test >= fmt.radix)
					buffer.digits[buffer.count++] = uint8_t(test / fmt.radix);
				buffer.digits[buffer.count++] = uint8_t(test % fmt.radix);
			}

			/* print the float bodies out and check if an exponent needs to be added */
			std::pair<int32_t, bool> printExponent{};
			if (fmt.mode == detail::DigitsMode::shortest)
				printExponent = detail::PrintShortestFloat<Type, Units>(sink, buffer, shortDistance, totalDigits, rawExponent, flMantissa, flExponent, fmt);
			else
				printExponent = detail::PrintCountedFloat<Type, Units>(sink, buffer, totalDigits, flExponent, fmt);

			/* check if the exponent needs to be written out */
			if (!printExponent.second)
				return;
			str::CodepointTo<str::CodeError::nothing>(sink, U"eE^^"[(fmt.upperCase ? 0x01 : 0x00) + (fmt.radix > 12 ? 0x02 : 0x00)], 1);
			str::CodepointTo<str::CodeError::nothing>(sink, --printExponent.first < 0 ? U'-' : U'+', 1);

			/* write the exponent to the sink */
			detail::PrintInteger<uint32_t>(sink, uint32_t(detail::NumAbs(printExponent.first)), fmt.radix, 2, false, fmt.upperCase);
		}
		template <class Type>
		constexpr void PrintFloat(auto& sink, Type num, size_t precision, detail::FloatFormat fmt) {
			using Limits = std::numeric_limits<Type>;
			static_assert(detail::PrintFloatDigits<Type> >= size_t(Limits::digits) + detail::DigitsIn32Bit[str::MinRadix], "Digit-buffer must at least hold the digits of any radix plus one pack of produced digits");
			static_assert(detail::CheckFloatRequirements<Type>());

			/* check if the value is negative and extract the sign */
			if (std::signbit(num)) {
				str::CodepointTo<str::CodeError::nothing>(sink, U'-', 1);
				num = -num;
			}

			/* check if a prefix should be added */
			if (fmt.prefix)
				detail::PrintPrefix(sink, fmt.radix, fmt.upperCase);

			/* check if the value is a non-finite value and if a special-char needs to be inserted to differentiate it from ordinary numbers */
			if (!std::isfinite(num)) {
				if (fmt.radix > detail::MaxRadixBeforeSpecialChar)
					str::CodepointTo<str::CodeError::nothing>(sink, U'#', 1);
				if (std::isinf(num))
					str::FastcodeAllTo<str::CodeError::nothing>(sink, fmt.upperCase ? U"INF" : U"inf");
				else
					str::FastcodeAllTo<str::CodeError::nothing>(sink, fmt.upperCase ? U"NAN" : U"nan");
				return;
			}

			/* check if the shortest digits should be used and compute the largest number of digits, which can be necessary
			*	for the value to parse back to itself (+1 for rounding and imprecisions) and otherwise limit the precision */
			intptr_t totalDigits = 0;
			fmt.mode = (precision == str::ShortestPrecision ? detail::DigitsMode::shortest : detail::DigitsMode::provided);
			if (fmt.mode == detail::DigitsMode::shortest) {
				totalDigits = intptr_t(std::ceil(Limits::digits / detail::LogBase2[fmt.radix])) + 1;
				fmt.fullDigits = false;
			}
			else {
				/* clamp the precision to ensure that calculations cannot result in overflows of intptr_t's */
				totalDigits = intptr_t(std::min<size_t>(precision, str::MaxPrecision));

				/* convert the precision to the number of significant digits (general: already significant digits, but at least one; scientific: one
				*	digit before the point; fixed: depends on the exponent, and will therefore be resolved once the exponent has been computed) */
				if (fmt.significance || fmt.general)
					totalDigits = std::max<intptr_t>(1, totalDigits);
				else if (fmt.scientific)
					++totalDigits;
				else
					fmt.mode = detail::DigitsMode::afterPoint;
			}

			/* decompose the float into its exponent and mantissa as a pure integer (the exponent must fit into a 32-bit float, as the
			*	type cannot have exponent outside of the safe-area; shift by digits - 1 and multiply by two to not get UB for digits=64) */
			int exp = 0;
			uint64_t flMantissa = uint64_t(std::frexp(num, &exp) * Type(uint64_t(0x01) << (Limits::digits - 1)) * 2);
			int32_t flExponent = int32_t(exp);

			/* check if the value is null, or lies below the rounding digit of the digits after the point (the estimated
			*	exponent is never smaller than the actual exponent), and print the null-representation as fast way out */
			if (flMantissa == 0 || (fmt.mode == detail::DigitsMode::afterPoint && totalDigits + intptr_t(std::ceil(flExponent / detail::LogBase2[fmt.radix])) < 0)) {
				/* produce the null-string and add the decimal point and chain of remaining nulls (at least one null for the fraction-tail) */
				str::CodepointTo<str::CodeError::nothing>(sink, U'0', 1);
				if (!fmt.fullDigits)
					totalDigits = 0;
				else if (fmt.mode != detail::DigitsMode::afterPoint)
					--totalDigits;
				if (totalDigits <= 0 && fmt.tail == detail::FloatTail::fraction)
					totalDigits = 1;
				if (totalDigits > 0) {
					str::CodepointTo<str::CodeError::nothing>(sink, U'.', 1);
					str::CodepointTo<str::CodeError::nothing>(sink, U'0', size_t(totalDigits));
				}
				else if (fmt.tail == detail::FloatTail::dot)
					str::CodepointTo<str::CodeError::nothing>(sink, U'.', 1);

				/* check if an exponent needs to be added */
				if (fmt.scientific) {
					str::CodepointTo<str::CodeError::nothing>(sink, U"eE^^pPpP"[(fmt.upperCase ? 0x01 : 0x00) + (fmt.radix > 12 ? 0x02 : 0x00) + (fmt.hexFloat ? 0x04 : 0x00)], 1);
					str::CodepointTo<str::CodeError::nothing>(sink, U'+', 1);
					str::CodepointTo<str::CodeError::nothing>(sink, U'0', (fmt.hexFloat ? 1 : 2));
				}
				return;
			}

			/* check if a hex-string should be produced and dispatch the call to the handler (will always be scientific style) */
			if (fmt.hexFloat) {
				detail::PrintHexFloat(sink, totalDigits, flExponent - Limits::digits, flMantissa, fmt);
				return;
			}

			/* compute the number of data-packages, which allow an exact conversion of any value of the given type and any radix (numerator and denominator
			*	are at most the mantissa scaled by the largest power of the type; three padding units for division digits, scratch-pad and alignment) */
			constexpr uint32_t paddingUnits = 3;
			constexpr uint32_t exactUnits = (uint32_t(std::max<int32_t>(Limits::max_exponent, 2 * Limits::digits - Limits::min_exponent)) + detail::PackBits - 1) / detail::PackBits + paddingUnits;
			constexpr uint32_t largeUnits = std::min<uint32_t>(exactUnits, detail::PrintFloatLargeUnits);
			constexpr uint32_t smallUnits = std::min<uint32_t>(exactUnits, detail::PrintFloatSmallUnits);

			/* compute the required number mantissa bits for the result */
			double bitsRequired = double(totalDigits) * detail::LogBase2[fmt.radix];

			/* check if the after-point mode is requested, in which case all digits of the integer component are required as well */
			if (fmt.mode == detail::DigitsMode::afterPoint)
				bitsRequired = std::max<double>(0, bitsRequired + double(flExponent));

			/* check if the shortest digits might be written in fixed notation, in which case the entire integer component might be produced */
			else if (fmt.mode == detail::DigitsMode::shortest && !fmt.scientific) {
				intptr_t beforePoint = intptr_t(std::ceil(flExponent / detail::LogBase2[fmt.radix]));

				/* compute the estimated scientific length of the string, as the fixed notation will only be picked if
				*	its not longer than scientific, which is at most all digits, the point, and the printed exponent) */
				if (fmt.general && beforePoint > totalDigits) {
					intptr_t scientific = totalDigits + 5;
					for (uint32_t rest = uint32_t(beforePoint) / (fmt.radix * fmt.radix); rest > 0; rest /= fmt.radix)
						++scientific;
					beforePoint = std::min<intptr_t>(beforePoint, scientific);
				}
				bitsRequired = std::max<double>(bitsRequired, double(beforePoint) * detail::LogBase2[fmt.radix]);
			}

			/* add an exponent correction (due to calculation errors) and one mantissa-size (for mantissas
			*	close to rounding decisions), and clamp the bits to the practical full size of the source value */
			bitsRequired += double(std::bit_width(uint32_t(detail::NumAbs(flExponent)))) * 2 + Limits::digits;
			bitsRequired = std::min<double>(bitsRequired, double(detail::NumAbs(flExponent)) + Limits::digits);

			/* compute the actual required number of data-packs and clamp it to the upper limit for holding the entire calculation precisely */
			uint32_t dataPackages = uint32_t(std::min<double>(exactUnits, std::ceil(bitsRequired / detail::PackBits) + paddingUnits));

			/* select the smallest large-integer, which is able to hold the given data packages (will always select one, as either the packs fit into the large set, which is
			*	less/equal to exact-count, or the packs required are larger than the large count, in which case the large count must be less than the exact upper bound) */
			if (dataPackages <= smallUnits)
				detail::PrintNormalFloat<Type, smallUnits>(sink, totalDigits, flExponent, flMantissa, fmt, dataPackages);
			else if (dataPackages <= largeUnits)
				detail::PrintNormalFloat<Type, largeUnits>(sink, totalDigits, flExponent, flMantissa, fmt, dataPackages);
			else if constexpr (largeUnits < exactUnits)
				detail::PrintNormalFloat<Type, 0>(sink, totalDigits, flExponent, flMantissa, fmt, dataPackages);
		}
	}

	/* print float with optional leading [-] for the given radix to the sink (use str::HexFloat-radix to print hex-floats) */
	constexpr void FloatTo(str::IsSink auto&& sink, const str::IsFloat auto& num, str::ArgsFloat args = {}) {
		using NumType = std::remove_cvref_t<decltype(num)>;

		/* check if a hex-float has been requested and ensure the radix is valid */
		detail::FloatFormat fmt{};
		fmt.hexFloat = (args.radix == str::HexFloat);
		if (fmt.hexFloat)
			fmt.radix = 16;
		else if (args.radix < str::MinRadix || args.radix > str::MaxRadix)
			fmt.radix = 10;
		else
			fmt.radix = uint32_t(args.radix);

		/* decode the style requirements */
		fmt.prefix = (args.numStyle == str::NumStyle::lowerWithPrefix || args.numStyle == str::NumStyle::upperWithPrefix);
		fmt.upperCase = (args.numStyle == str::NumStyle::upper || args.numStyle == str::NumStyle::upperWithPrefix);
		fmt.significance = args.significance;
		switch (args.fltStyle) {
		case str::FloatStyle::fixedFullInt:
			fmt.scientific = false, fmt.general = false, fmt.fullDigits = true, fmt.tail = detail::FloatTail::integer;
			break;
		case str::FloatStyle::fixedFullDot:
			fmt.scientific = false, fmt.general = false, fmt.fullDigits = true, fmt.tail = detail::FloatTail::dot;
			break;
		case str::FloatStyle::fixedFullFrac:
			fmt.scientific = false, fmt.general = false, fmt.fullDigits = true, fmt.tail = detail::FloatTail::fraction;
			break;
		case str::FloatStyle::fixedShortInt:
			fmt.scientific = false, fmt.general = false, fmt.fullDigits = false, fmt.tail = detail::FloatTail::integer;
			break;
		case str::FloatStyle::fixedShortDot:
			fmt.scientific = false, fmt.general = false, fmt.fullDigits = false, fmt.tail = detail::FloatTail::dot;
			break;
		case str::FloatStyle::fixedShortFrac:
			fmt.scientific = false, fmt.general = false, fmt.fullDigits = false, fmt.tail = detail::FloatTail::fraction;
			break;
		case str::FloatStyle::scientificFullInt:
			fmt.scientific = true, fmt.general = false, fmt.fullDigits = true, fmt.tail = detail::FloatTail::integer;
			break;
		case str::FloatStyle::scientificFullDot:
			fmt.scientific = true, fmt.general = false, fmt.fullDigits = true, fmt.tail = detail::FloatTail::dot;
			break;
		case str::FloatStyle::scientificFullFrac:
			fmt.scientific = true, fmt.general = false, fmt.fullDigits = true, fmt.tail = detail::FloatTail::fraction;
			break;
		case str::FloatStyle::scientificShortInt:
			fmt.scientific = true, fmt.general = false, fmt.fullDigits = false, fmt.tail = detail::FloatTail::integer;
			break;
		case str::FloatStyle::scientificShortDot:
			fmt.scientific = true, fmt.general = false, fmt.fullDigits = false, fmt.tail = detail::FloatTail::dot;
			break;
		case str::FloatStyle::scientificShortFrac:
			fmt.scientific = true, fmt.general = false, fmt.fullDigits = false, fmt.tail = detail::FloatTail::fraction;
			break;
		case str::FloatStyle::generalFullInt:
			fmt.scientific = false, fmt.general = true, fmt.fullDigits = true, fmt.tail = detail::FloatTail::integer;
			break;
		case str::FloatStyle::generalFullDot:
			fmt.scientific = false, fmt.general = true, fmt.fullDigits = true, fmt.tail = detail::FloatTail::dot;
			break;
		case str::FloatStyle::generalFullFrac:
			fmt.scientific = false, fmt.general = true, fmt.fullDigits = true, fmt.tail = detail::FloatTail::fraction;
			break;
		case str::FloatStyle::generalShortInt:
			fmt.scientific = false, fmt.general = true, fmt.fullDigits = false, fmt.tail = detail::FloatTail::integer;
			break;
		case str::FloatStyle::generalShortDot:
			fmt.scientific = false, fmt.general = true, fmt.fullDigits = false, fmt.tail = detail::FloatTail::dot;
			break;
		case str::FloatStyle::generalShortFrac:
			fmt.scientific = false, fmt.general = true, fmt.fullDigits = false, fmt.tail = detail::FloatTail::fraction;
			break;
		}

		/* check if a hex-float with general style has been selected, which will be
		*	defaulted to scientific, and fixed-styles will simply result in radix=16 floats */
		if (fmt.hexFloat) {
			if (fmt.general)
				fmt.scientific = true, fmt.general = false;
			else if (!fmt.scientific)
				fmt.hexFloat = false;
		}

		/* print the formatted float */
		detail::PrintFloat<NumType>(sink, num, args.precision, fmt);
	}

	/* write the float to an object of the given sink-type using str::FloatTo and return it */
	template <str::IsSink SinkType>
	constexpr SinkType Float(const str::IsFloat auto& num, const str::ArgsFloat args = {}) {
		SinkType sink{};
		str::FloatTo(sink, num, args);
		return sink;
	}
}
