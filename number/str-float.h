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
*/
namespace str {
	/*
	*	general: fixed or scientific, depending on precision and magnitude of number
	*	example: fixed: 100.00; scientific: 1.0000e+02
	*	example: full: 10.0000; trim: 10.0; short: 10
	*/
	enum class FloatStyle : uint8_t {
		generalFull,
		generalTrim,
		generalShort,
		fixedFull,
		fixedTrim,
		fixedShort,
		scientificFull,
		scientificTrim,
		scientificShort,

		/* common mappings */
		general = generalShort,
		scientific = scientificFull,
		fixed = fixedFull
	};

	/* to be used for number arguments (precision of 0 implies shortest
	*	number of digits, which still parse back to the identical value) */
	struct ArgsFloat {
		size_t precision = 0;
		size_t radix = 10;
		str::FloatStyle fltStyle = str::FloatStyle::general;
		str::NumStyle numStyle = str::NumStyle::lower;
	};

	namespace detail {
		/* own definition to be constexpr */
		template <class Type>
		inline constexpr Type NumAbs(Type v) {
			return (v < 0 ? -v : v);
		}

		inline constexpr uint8_t BitsForNumber(uint64_t v) {
			if (v == 0)
				return 0;

			/* check if the value is smaller than 32-bit and look for the value to become zero */
			if (v <= std::numeric_limits<uint32_t>::max()) {
				uint8_t bits = 1;
				while (v >> bits)
					++bits;
				return bits;
			}

			/* find the highest set bit */
			uint8_t bit = 63;
			while ((v & (uint64_t(0x01) << bit)) == 0x00)
				--bit;
			return (bit + 1);
		}

		inline constexpr bool RoundToNearestRoundUp(uint64_t lowerMantissa, uint64_t topTail) {
			bool lowestBit = (lowerMantissa & 0x01) != 0;
			bool firstTailBit = (topTail >> 63) != 0;
			bool tailIsZero = (topTail << 1) == 0;

			/* check if the value should be rounded (based on rounding towards nearest) */
			return firstTailBit && (!tailIsZero || lowestBit);
		}

		/* smallest exponent in scientific notation, for which the general style will still use the fixed notation */
		static constexpr int32_t GeneralMinFixedExponent = -4;

		/* to differentiate nan/inf from normal numbers */
		static constexpr uint32_t MaxRadixBeforeSpecialChar = std::min<uint32_t>(
			std::max<uint32_t>({ detail::AsciiDigitMap[U'i'], detail::AsciiDigitMap[U'n'], detail::AsciiDigitMap[U'f'] }),
			std::max<uint32_t>({ detail::AsciiDigitMap[U'n'], detail::AsciiDigitMap[U'a'], detail::AsciiDigitMap[U'n'] })
		);

		struct NonFiniteOut {
			size_t consumed = 0;
			bool nan = false;
		};
		template <class ChType>
		constexpr detail::NonFiniteOut ParseFloatNonFinite(const std::basic_string_view<ChType>& view, size_t radix, str::Decoded dec) {
			size_t consumed = 0;

			/* check if a special character is required */
			if (radix > detail::MaxRadixBeforeSpecialChar) {
				if (dec.cp != U'#')
					return detail::NonFiniteOut{};
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(consumed += dec.consumed));
			}

			/* check if it could be a nan or inf */
			bool nan = false;
			if (dec.cp == U'n' || dec.cp == U'N')
				nan = true;
			else if (dec.cp != U'i' && dec.cp != U'I')
				return detail::NonFiniteOut{};

			/* fetch and validate the remaining characters for the three lettered short versions */
			const char32_t* mask = U"nfanNFAN";
			for (size_t i = 0; i < 2; ++i) {
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(consumed += dec.consumed));
				if (dec.cp != mask[i + (nan ? 2 : 0)] && dec.cp != mask[i + (nan ? 2 : 0) + 4])
					return detail::NonFiniteOut{};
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

		struct MantissaOut {
			size_t consumed = 0;
			uint64_t mantissa = 0;
			int64_t dotOffset = 0;
			uint8_t shift = 0;
			int8_t range = 0;
			bool invalid = true;
			bool trailIsNonNull = false;
		};
		template <class ChType>
		constexpr detail::MantissaOut ParseFloatMantissa(const std::basic_string_view<ChType>& view, size_t radix, str::Decoded& dec) {
			detail::MantissaOut out;

			/* setup the number of digits to be processed (maximum plus one, where the last digit is used to fill remaining bits) */
			uint64_t valueLimit = std::numeric_limits<uint64_t>::max() / radix;
			uint64_t valueLastDigit = std::numeric_limits<uint64_t>::max() % radix;

			/* parse the entire mantissa (integer component and fractional part) */
			bool inFraction = false, hasValue = false, valueClosed = false;
			while (dec.cp != str::Invalid) {
				size_t digit = 0;

				/* extract the digit or check if its the dot */
				if ((digit = detail::AsciiDigitMap[dec.cp]) >= radix) {
					if (dec.cp != U'.' || inFraction)
						break;
					inFraction = true;
				}
				else {
					/* mark the result as valid as it contains at least one digit */
					out.invalid = false;

					/* update the dot-offset as either the ignored digits of the integer part or the considered digits of the fractional part
					*	(check if dot-offset overflows - should in reality never happen; limited to allow the offset to be scaled for hex-floats) */
					if (inFraction) {
						if (!valueClosed && out.range == 0 && --out.dotOffset == std::numeric_limits<int64_t>::min() / 4)
							out.range = -1;
					}
					else if (valueClosed && out.range == 0 && ++out.dotOffset == std::numeric_limits<int64_t>::max() / 4)
						out.range = 1;

					/* check if an actual digit has been encountered and add it to the mantissa-accumulation */
					if (!valueClosed && (hasValue || dec.cp != U'0')) {
						hasValue = true;

						/* check if the digit can be added without the chance of an overflow */
						if (out.mantissa < valueLimit || (out.mantissa == valueLimit && digit <= valueLastDigit))
							out.mantissa = radix * out.mantissa + digit;

						else {
							/* the digit must be the last digit, in which case the multiplication must be split up as it might
							*	overflow the mantissa (the addition of the digit/upper part of the low mantissa cannot overflow
							*	the mantissa as a 32x32 bit multiplication with a small radix-value cannot overflow the 64bit value) */
							uint64_t lMantissa = uint64_t(radix) * uint64_t(uint32_t(out.mantissa)) + digit;
							uint64_t uMantissa = uint64_t(radix) * uint64_t(out.mantissa >> 32) + uint32_t(lMantissa >> 32);

							/* find the number of bits in the upper mantissa and construct the final mantissa value */
							out.shift = detail::BitsForNumber(uMantissa >> 32);
							out.mantissa = (uMantissa << (32 - out.shift)) | (uint64_t(uint32_t(lMantissa)) >> out.shift);

							/* mark the value as closed as any additional information will not affect the
							*	accumulated mantissa and update the trailing-flag for the discarded bits */
							valueClosed = true;
							out.trailIsNonNull = ((lMantissa & ~(~uint64_t(0) << out.shift)) != 0);
						}
					}

					/* check if the value is closed and the tail is non-zero (necessary for rounding) */
					else if (valueClosed && dec.cp != U'0')
						out.trailIsNonNull = true;
				}

				/* decode the next character */
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(out.consumed += dec.consumed));
			}
			return out;
		}

		struct ExponentOut {
			size_t consumed = 0;
			int64_t exponent = 0;
			int8_t range = 0;
			bool invalid = false;
		};
		template <class ChType>
		constexpr detail::ExponentOut ParseFloatExponent(const std::basic_string_view<ChType>& view, size_t radix, str::Decoded& dec) {
			detail::ExponentOut out;

			/* extract a potential sign of the exponent */
			bool expNegative = false;
			if (dec.cp == U'+' || dec.cp == U'-') {
				expNegative = (dec.cp == U'-');
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(out.consumed += dec.consumed));
			}

			/* parse the exponent and check if an invalid exponent has been encountered */
			auto [value, consumed, overflow] = detail::ParseRawInteger<int64_t, ChType>(view.substr(out.consumed), radix, dec, expNegative);
			if (consumed == 0) {
				out.invalid = true;
				return out;
			}
			out.consumed += consumed;
			out.exponent = value;

			/* check if an overflow error occurred and return the value */
			if (overflow)
				out.range = (expNegative ? -1 : 1);
			return out;
		}

		template <class Type, size_t Units>
		constexpr std::pair<Type, int8_t> ConstructFloat(uint64_t mantissa, uint8_t manShift, int32_t exponent, uint32_t radix, bool hexFloat, bool trailIsNull) {
			uint64_t flMantissa = 0, flTail = 0;
			int flExponent = 0;

			/* check if this is a hex-float, in which case the exponent only needs to be corrected by the mantissa-shift
			*	(exponent is guaranteed to fit into an integer) and otherwise use the large-integers to produce the bits */
			if (hexFloat) {
				flExponent = int(exponent + manShift);
				flMantissa = mantissa;
				flTail = (trailIsNull ? 0x00 : 0x01);
			}
			else {
				/* compute the binary exponent of the number and the number of bits of the mantissa (exponent is guaranteed to fit into an integer;
				*	manShift can be ignored, as it cancels out when scaling the mantissa, compared to dividing it by the mantissa-bits) */
				flExponent = int(std::ceil(exponent * detail::LogBase2[radix]));
				int32_t manDigits = detail::BitsForNumber(mantissa);

				/* construct the numerator and denominator of the large type used to compute the final bits */
				detail::LargeInt<Units> numerator = detail::LargeLoad<Units>(mantissa, 0), denominator = detail::LargeLoad<Units>(1, 0);
				flExponent += manDigits;
				if (flExponent > 0)
					denominator = detail::LargePow<Units>(denominator, 2, uint32_t(flExponent));
				else if (flExponent < 0)
					numerator = detail::LargePow<Units>(numerator, 2, uint32_t(-flExponent));
				if (exponent > 0)
					numerator = detail::LargePow<Units>(numerator, radix, uint32_t(exponent));
				else if (exponent < 0)
					denominator = detail::LargePow<Units>(denominator, radix, uint32_t(-exponent));

				/* loop until the required number of mantissa-bits have been extracted */
				uint32_t fetchedBits = 0, requiredBits = uint32_t(std::numeric_limits<Type>::digits);
				do {
					/* compute the number of bits to extract this iteration and perform the multiply/division */
					uint32_t numberOfBits = std::min<uint32_t>(requiredBits - fetchedBits, 24);
					detail::LargeMul<Units>(numerator, uint32_t(0x01) << numberOfBits);
					uint32_t temp = detail::LargeDiv<Units>(numerator, denominator);

					/* check if this is the initial number, in which case any leading bits need to be corrected for */
					if (fetchedBits == 0) {
						uint32_t actual = detail::BitsForNumber(temp);
						flExponent -= int(numberOfBits - actual);
						numberOfBits = actual;
					}

					/* update the overall fetched bits and the mantissa with the newly fetched bits */
					fetchedBits += numberOfBits;
					flMantissa = (flMantissa << numberOfBits) | temp;
				} while (fetchedBits < requiredBits);
				flExponent = flExponent + manShift - std::numeric_limits<Type>::digits;

				/* extract the rounding information */
				detail::LargeMul<Units>(numerator, 0x02);
				bool tailBit = (detail::LargeDiv<Units>(numerator, denominator) != 0);
				flTail = (uint64_t(tailBit ? 0x01 : 0x00) << 63) | ((trailIsNull && numerator.size == 0) ? 0x00 : 0x01);
			}

			/* check if bits of the mantissa need to be dropped into the tail, as the mantissa either
			*	contains too many bits, or the value is subnormal and can therefore hold fewer bits */
			int32_t flBits = detail::BitsForNumber(flMantissa);
			int32_t flDropped = (flBits - std::numeric_limits<Type>::digits) + std::max<int32_t>(0, std::numeric_limits<Type>::min_exponent - (flExponent + flBits));
			if (flDropped > 0) {
				flTail = (flDropped > 64 ? 0x01 : (flMantissa << (64 - flDropped))) | (flTail != 0 ? 0x01 : 0x00);
				flMantissa = (flDropped >= 64 ? 0 : (flMantissa >> flDropped));
				flExponent += flDropped;
			}

			/* check if the mantissa needs to be rounded up and update it and the exponent accordingly */
			if (detail::RoundToNearestRoundUp(flMantissa, flTail)) {
				if (flMantissa == std::numeric_limits<uint64_t>::max()) {
					flMantissa >>= 1;
					++flExponent;
				}
				++flMantissa;
			}

			/* construct the final value and check if an overflow/underflow occurred */
			errno = 0;
			Type value = std::ldexp(Type(flMantissa), flExponent);
			if (errno == ERANGE || value == 0.0 || !std::isfinite(value))
				return { Type(), int8_t(exponent < 0 ? -1 : 1) };
			return { value, int8_t(0) };
		}

		template <class Type, class ChType>
		constexpr str::ParsedNum ParseFloat(Type& num, const std::basic_string_view<ChType>& view, size_t radix, bool negative, bool hexFloat) {
			using Limits = std::numeric_limits<Type>;

			/* validate the float-type is usable (to ensure the exponent cannot trigger any overflow in the power-operations) */
			static_assert(Limits::digits <= 64, "Type must have mantissa smaller than/equal to 64-bit");
			static_assert(Limits::radix == 2, "Type must use exponent-base two");
			static_assert(Limits::min_exponent >= -detail::LargeIntSafeExponentLimit, "Type must have an exponent safe to be handled by large integers");
			static_assert(Limits::max_exponent <= detail::LargeIntSafeExponentLimit, "Type must have an exponent safe to be handled by large integers");
			static_assert(sizeof(int) >= sizeof(int32_t), "Large integer requires the integer type to be at least 32-bit");
			size_t totalConsumed = 0;

			/* check if the value is an inf/nan number (ignore any errors as the characters can otherwise just be parsed as normal numbers) */
			str::Decoded dec = str::GetAscii<str::CodeError::nothing>(view);
			detail::NonFiniteOut nonFinite = detail::ParseFloatNonFinite<ChType>(view, radix, dec);
			if (nonFinite.consumed > 0) {
				Type value = (nonFinite.nan ? (Limits::has_quiet_NaN ? Limits::quiet_NaN() : Limits::signaling_NaN()) : Limits::infinity());
				num = (negative ? -value : value);
				return str::ParsedNum{ nonFinite.consumed, str::NumResult::valid };
			}

			/* parse the mantissa and check if an error occurred (ignore range errors for now; radix will already be 16 for hex-floats) */
			detail::MantissaOut mantissa = detail::ParseFloatMantissa<ChType>(view, radix, dec);
			totalConsumed += mantissa.consumed;
			if (mantissa.invalid) {
				num = (negative ? -Type(0) : Type(0));
				return str::ParsedNum{ totalConsumed, str::NumResult::invalid };
			}

			/* check if an exponent has been detected and parse it */
			detail::ExponentOut exponent;
			if (hexFloat ? (dec.cp == U'p' || dec.cp == U'P') : (dec.cp == U'e' || dec.cp == U'E' || dec.cp == U'^')) {
				size_t indicator = dec.consumed;
				dec = str::GetAscii<str::CodeError::nothing>(view.substr(totalConsumed + indicator));

				/* parse the exponent and check if it is incomplete, in which case
				*	the exponent indicator is not considered part of the number */
				exponent = detail::ParseFloatExponent<ChType>(view.substr(totalConsumed + indicator), (hexFloat ? 10 : radix), dec);
				if (exponent.invalid)
					exponent = detail::ExponentOut{};
				else
					totalConsumed += indicator + exponent.consumed;
			}

			/* check if a range-error occurred */
			int8_t range = mantissa.range;
			if (range == 0)
				range = exponent.range;

			/* apply the shift to the exponent, based on the encountered fractional digits, and check if a range-error occurred */
			if (range == 0 && mantissa.dotOffset != 0) {
				int64_t shift = (hexFloat ? mantissa.dotOffset * 4 : mantissa.dotOffset);
				if (shift < 0 ? (exponent.exponent < std::numeric_limits<int64_t>::min() - shift) : (exponent.exponent > std::numeric_limits<int64_t>::max() - shift))
					range = (shift < 0 ? -1 : 1);
				else
					exponent.exponent += shift;
			}

			/* validate the range of the exponent */
			if (range == 0 && detail::NumAbs(double(exponent.exponent) * detail::LogBase2[radix]) > detail::LargeIntSafeExponentLimit)
				range = (exponent.exponent < 0 ? -1 : 1);

			/* check if the mantissa is null, in which case any range-errors are ignored */
			if (mantissa.mantissa == 0) {
				num = (negative ? -Type(0) : Type(0));
				return str::ParsedNum{ totalConsumed, str::NumResult::valid };
			}

			/* construct the final float value */
			if (range == 0) {
				std::pair<Type, int8_t> result = detail::ConstructFloat<Type, 6>(mantissa.mantissa, mantissa.shift, int32_t(exponent.exponent), uint32_t(radix), hexFloat, !mantissa.trailIsNonNull);

				/* check if a valid result has been found and return it */
				if (result.second == 0) {
					num = (negative ? -result.first : result.first);
					return str::ParsedNum{ totalConsumed, str::NumResult::valid };
				}
				range = result.second;
			}

			/* setup the range-error value and return the response */
			Type value = (range < 0 ? Type(0.0) : Limits::infinity());
			num = (negative ? -value : value);
			return str::ParsedNum{ totalConsumed, str::NumResult::range };
		}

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

		constexpr void PrintHexFloat(auto& sink, intptr_t totalDigits, int32_t flExponent, uint64_t flMantissa, str::FloatStyle style, bool upperCase) {
			/* write out the first implicit 1 and patch the digit count */
			str::CodepointTo<str::CodeError::nothing>(sink, U'1', 1);
			--totalDigits;

			/* find the topmost bit to be to the right of the point (must exist as the mantissa cannot be null) and check if the value should be rounded up */
			int32_t topBit = detail::BitsForNumber(flMantissa) - 1, dropped = int32_t(topBit - totalDigits * 4);
			if (dropped > 0) {
				/* remove the bits to be dropped */
				uint64_t droppedBits = (flMantissa << (64 - dropped));
				flMantissa >>= dropped;
				flExponent += dropped;
				topBit -= dropped;

				/* check if the value should be rounded up and if the rounding will overflow the topmost bit */
				if (detail::RoundToNearestRoundUp(flMantissa, droppedBits)) {
					++flMantissa;
					if (((flMantissa >> topBit) & 0x01) == 0)
						++topBit;
				}
			}

			/* adjust the exponent based on the actual position of the point */
			flExponent += topBit;

			/* write the digits out (no need to keep track of last-digits, only of nulls) */
			const char32_t* digitSet = (upperCase ? detail::DigitUpper : detail::DigitLower);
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

			/* check if remaining nulls need to be written out (style can only be one of the scientific styles) */
			if (style == str::FloatStyle::scientificFull)
				detail::FlushFloatDigits(sink, U'0', delayed, digitsBeforePoint);
			else if (style == str::FloatStyle::scientificTrim && digitsBeforePoint >= 0)
				detail::FlushFloatDigits(sink, U'0', digitsBeforePoint + 1, digitsBeforePoint);

			/* write the exponent out */
			str::CodepointTo<str::CodeError::nothing>(sink, upperCase ? U'P' : U'p', 1);
			str::CodepointTo<str::CodeError::nothing>(sink, flExponent < 0 ? U'-' : U'+', 1);
			if (flExponent < 0)
				flExponent = -flExponent;

			/* write the exponent to the sink */
			detail::PrintInteger<uint32_t>(sink, uint32_t(flExponent), 10, 1, false, upperCase);
		}

		template <class Type, size_t Units>
		constexpr void PrintNormalFloat(auto& sink, intptr_t totalDigits, int32_t rawExponent, uint64_t flMantissa, str::FloatStyle style, uint32_t radix, bool upperCase, uint32_t capacity) {
			/* compute the exponent, which can be off by one due to it being computed on the largest potential value, based
			*	on the exponent, but the logarithm might be imprecise (cannot overflow as the value can at most shrink) */
			int32_t flExponent = int32_t(std::ceil(rawExponent / detail::LogBase2[radix]));

			/* decrease the exponent already by one, as the upcoming test for the first digits to
			*	correct the exponent would otherwise have to perform an additional multiplication */
			--flExponent;

			/* setup the numerator and denominator to be used for the digit generation (one of the exponents will be positive */
			detail::LargeInt<Units> numerator = detail::LargeLoad<Units>(flMantissa, capacity), denominator = detail::LargeLoad<Units>(1, capacity);
			rawExponent -= std::numeric_limits<Type>::digits;
			if (rawExponent > 0)
				numerator = detail::LargePow<Units>(numerator, 2, uint32_t(rawExponent));
			else if (rawExponent < 0)
				denominator = detail::LargePow<Units>(denominator, 2, uint32_t(-rawExponent));
			if (flExponent > 0)
				denominator = detail::LargePow<Units>(denominator, radix, uint32_t(flExponent));
			else if (flExponent < 0)
				numerator = detail::LargePow<Units>(numerator, radix, uint32_t(-flExponent));

			/* digit-state to hold all of the produced digits (already insert the
			*	intermediate digits, which are produced while correcting the exponent) */
			uint32_t digits[32] = { 0 };
			uint32_t next = detail::DigitsIn32Bit[radix];

			/* produce the first digits to check if the exponent needs to be corrected (no need
			*	for initial multiplication, as the exponent has already been decreased by one) */
			uint32_t expPatchTest = detail::LargeDiv<Units>(numerator, denominator);
			if (expPatchTest != 0) {
				flExponent += (expPatchTest >= radix ? 2 : 1);

				/* extract the already produced digits */
				digits[--next] = (expPatchTest % radix);
				if (expPatchTest >= radix)
					digits[--next] = (expPatchTest / radix);
			}

			/* check whether or not the scientific mode should be used */
			bool scientific = (style == str::FloatStyle::scientificShort || style == str::FloatStyle::scientificTrim || style == str::FloatStyle::scientificFull);
			bool general = (style == str::FloatStyle::generalShort || style == str::FloatStyle::generalTrim || style == str::FloatStyle::generalFull);
			if (general)
				scientific = (flExponent > totalDigits || flExponent <= detail::GeneralMinFixedExponent);

			/* setup the visual properties of the string formatting from the style */
			intptr_t digitsBeforePoint = (scientific ? 1 : std::max<intptr_t>(1, flExponent));
			const char32_t* digitSet = (upperCase ? detail::DigitUpper : detail::DigitLower);

			/* produce the given number of digits and keep track of trailing lowest/highest digits, in order to remove trailing nulls/handle
			*	rounding (initialize the state to consider the initial nulls to be added to the output as already encountered) */
			uint32_t lastDigit = 0, roundingDigit = 0;
			intptr_t delayed = (scientific || flExponent > 0 ? 0 : intptr_t(flExponent - 1));
			for (intptr_t i = 0;; ++i) {
				/* check if the next digits need to be computed and extract the next digit to be used */
				if (next >= detail::DigitsIn32Bit[radix]) {
					/* perform the large multiply-division */
					detail::LargeMul<Units>(numerator, detail::MagnitudeIn32Bit[radix]);
					uint32_t intDigits = detail::LargeDiv<Units>(numerator, denominator);

					/* check if the remaining digits are null */
					if (intDigits == 0 && numerator.size == 0 && delayed < 0) {
						delayed -= (totalDigits - i);
						roundingDigit = 0;
						break;
					}

					/* extract the digits from the integer */
					while (next > 0) {
						digits[--next] = intDigits % radix;
						intDigits /= radix;
					}
				}
				uint32_t digit = digits[next++];

				/* check if this is the last digit in which case it will only be used for rounding */
				if (i >= totalDigits) {
					roundingDigit = digit;
					break;
				}

				/* check if a null-digit has been encountered, in which case all previously delayed digits can be flushed */
				if (digit == 0) {
					/* check if a last-digit exists to be flushed and write it out and the chain of max-digits */
					if (delayed >= 0) {
						if (i > 0)
							detail::FlushFloatDigits(sink, digitSet[lastDigit], 1, digitsBeforePoint);
						detail::FlushFloatDigits(sink, digitSet[radix - 1], delayed, digitsBeforePoint);
						delayed = -1;
					}
					else
						--delayed;
				}

				/* check if a maximum digit has been encountered, in which case a new chain with a cached last-value can be started */
				else if (digit >= radix - 1 && (i > 0 || delayed < 0)) {
					/* check if the last chain was a chain of nulls */
					if (delayed < 0) {
						detail::FlushFloatDigits(sink, U'0', -delayed - 1, digitsBeforePoint);
						lastDigit = 0;
						delayed = 1;
					}
					else
						++delayed;
				}

				/* flush the last digits and keep the current digit as last digit */
				else {
					if (delayed < 0)
						detail::FlushFloatDigits(sink, U'0', -delayed, digitsBeforePoint);
					else {
						if (i > 0)
							detail::FlushFloatDigits(sink, digitSet[lastDigit], 1, digitsBeforePoint);
						detail::FlushFloatDigits(sink, digitSet[radix - 1], delayed, digitsBeforePoint);
					}
					lastDigit = digit;
					delayed = 0;
				}
			}

			/* check if the value should be rounded up or down (trivial if last digit is not exactly 0.5,
			*	otherwise it will be decided based on the last digit being odd/the remainder being null) */
			bool roundValueUp = false;
			if (2 * roundingDigit > radix)
				roundValueUp = true;
			else if (2 * roundingDigit == radix) {
				/* check if the remainder of the tail is zero */
				while (next < detail::DigitsIn32Bit[radix] && digits[next] == 0)
					++next;
				bool tailIsZero = (numerator.size == 0 && next == detail::DigitsIn32Bit[radix]);

				/* check if the value should be rounded */
				uint32_t lowerMantissa = (delayed == 0 ? lastDigit : (delayed > 0 ? radix - 1 : 0));
				roundValueUp = detail::RoundToNearestRoundUp(lowerMantissa, (uint64_t(0x01) << 63) | (tailIsZero ? 0x00 : 0x01));
			}

			/* for and odd radix, half would be an endless chain of middle digits, therefore use the first differing digit to decide the rounding */
			else if (2 * roundingDigit + 1 == radix) {
				while (next < detail::DigitsIn32Bit[radix] && digits[next] == roundingDigit)
					++next;
				if (next < detail::DigitsIn32Bit[radix])
					roundValueUp = (digits[next] > roundingDigit);
				else {
					/* compare the remainder of the tail to 0.5 */
					detail::LargeMul<Units>(numerator, 0x02);
					bool tailBit = (detail::LargeDiv<Units>(numerator, denominator) != 0);

					/* check if the value should be rounded */
					uint32_t lowerMantissa = (delayed == 0 ? lastDigit : (delayed > 0 ? radix - 1 : 0));
					roundValueUp = detail::RoundToNearestRoundUp(lowerMantissa, (uint64_t(tailBit ? 0x01 : 0x00) << 63) | (numerator.size == 0 ? 0x00 : 0x01));
				}
			}

			/* add the delayed non-zero digits and apply the rounding */
			if (delayed >= 0) {
				if (roundValueUp) {
					/* check for the edge-case of all digits being the highest-digit, in which case the rounding will be carried
					*	out of the digits (can only occur for fixed-style floats with at least one digit on the integer side) */
					if (lastDigit == radix - 1) {
						++flExponent;
						lastDigit = 0;

						/* check if the rounding moved the exponent across a boundary of the general style, in which
						*	case the style is changed (no digits have been written out yet, as all are delayed) */
						if (general && scientific != (flExponent > totalDigits || flExponent <= detail::GeneralMinFixedExponent)) {
							scientific = !scientific;
							digitsBeforePoint = 1;
							if (!scientific)
								detail::FlushFloatDigits(sink, U'0', 1 - flExponent, digitsBeforePoint);
						}
						else if (!scientific)
							++digitsBeforePoint;
					}

					/* check for the edge-case of the rounding being carried into the leading
					*	nulls, in which case the new digit replaces one of the flipped nulls */
					else if (delayed == totalDigits)
						--delayed;

					/* write the last value out (increased by one) and update the delayed-count as it now contains all flipped nulls */
					detail::FlushFloatDigits(sink, digitSet[lastDigit + 1], 1, digitsBeforePoint);
					delayed = -delayed;
				}

				/* no rounding needs to be performed, in which case all values can just be flushed */
				else {
					detail::FlushFloatDigits(sink, digitSet[lastDigit], 1, digitsBeforePoint);
					detail::FlushFloatDigits(sink, digitSet[radix - 1], delayed, digitsBeforePoint);
				}
			}
			else if (roundValueUp) {
				/* the last value was part of a chain of nulls, in which case the last digit is only be affected by the rounding */
				detail::FlushFloatDigits(sink, U'0', -delayed - 1, digitsBeforePoint);
				detail::FlushFloatDigits(sink, U'1', 1, digitsBeforePoint);
				delayed = 0;
			}

			/* check if remaining nulls need to be written out (as they have either been delayed or are missing to the decimal point) */
			intptr_t nulls = 0;
			if (delayed < 0 && (style == str::FloatStyle::fixedFull || style == str::FloatStyle::generalFull || style == str::FloatStyle::scientificFull))
				nulls = -delayed;
			if (nulls <= digitsBeforePoint && style != str::FloatStyle::fixedShort && style != str::FloatStyle::generalShort && style != str::FloatStyle::scientificShort)
				nulls = digitsBeforePoint + 1;
			else if (!scientific && nulls < digitsBeforePoint)
				nulls = digitsBeforePoint;
			detail::FlushFloatDigits(sink, U'0', nulls, digitsBeforePoint);

			/* check if the exponent needs to be written out */
			if (!scientific)
				return;
			str::CodepointTo<str::CodeError::nothing>(sink, U"eE^^"[(upperCase ? 0x01 : 0x00) + (radix > 12 ? 0x02 : 0x00)], 1);
			str::CodepointTo<str::CodeError::nothing>(sink, --flExponent < 0 ? U'-' : U'+', 1);
			flExponent = (flExponent < 0 ? -flExponent : flExponent);

			/* write the exponent to the sink */
			detail::PrintInteger<uint32_t>(sink, uint32_t(flExponent), radix, 2, false, upperCase);
		}

		template <class Type>
		constexpr void PrintFloat(auto& sink, Type num, str::FloatStyle style, uint32_t radix, size_t precision, bool addPrefix, bool upperCase, bool hexFloat) {
			using Limits = std::numeric_limits<Type>;

			/* validate the float-type is usable (to ensure the exponent cannot trigger any overflow in the power-operations) */
			static_assert(Limits::digits <= 64, "Type must have mantissa smaller than/equal to 64-bit");
			static_assert(Limits::radix == 2, "Type must use exponent-base two");
			static_assert(Limits::min_exponent >= -detail::LargeIntSafeExponentLimit, "Type must have an exponent safe to be handled by large integers");
			static_assert(Limits::max_exponent <= detail::LargeIntSafeExponentLimit, "Type must have an exponent safe to be handled by large integers");
			static_assert(sizeof(int) >= sizeof(int32_t), "Large integer requires the integer type to be at least 32-bit");

			/* check if the value is negative and extract the sign */
			if (std::signbit(num)) {
				str::CodepointTo<str::CodeError::nothing>(sink, U'-', 1);
				num = -num;
			}

			/* check if a prefix should be added */
			if (addPrefix) {
				char32_t c = (upperCase ? detail::PrefixUpper : detail::PrefixLower)[radix];
				if (c != U'_') {
					str::CodepointTo<str::CodeError::nothing>(sink, U'0', 1);
					str::CodepointTo<str::CodeError::nothing>(sink, c, 1);
				}
			}

			/* check if the value is a non-finite value and if a special-char needs to be inserted to differentiate it from ordinary numbers */
			if (!std::isfinite(num)) {
				if (radix > detail::MaxRadixBeforeSpecialChar)
					str::CodepointTo<str::CodeError::nothing>(sink, U'#', 1);
				if (std::isinf(num))
					str::FastcodeAllTo<str::CodeError::nothing>(sink, upperCase ? U"INF" : U"inf");
				else
					str::FastcodeAllTo<str::CodeError::nothing>(sink, upperCase ? U"NAN" : U"nan");
				return;
			}

			/* check if the precision needs to be default-initialized and compute it as the number of digits covered by the mantissa-bits
			*	and otherwise limit the precision to allow it to not overflow a signed intptr_t multiplied by at least 4 */
			intptr_t totalDigits = 0;
			if (precision > 0)
				totalDigits = intptr_t(std::min<size_t>(precision, (std::numeric_limits<intptr_t>::max() / 16) + 1));
			else
				totalDigits = std::max<intptr_t>(1, intptr_t(std::ceil(Limits::digits / detail::LogBase2[radix])));

			/* check if a hex-float with general style has been selected, which will be defaulted to scientific, and fixed-styles will simply result in radix=16 floats */
			if (hexFloat) {
				if (style == str::FloatStyle::generalFull)
					style = str::FloatStyle::scientificFull;
				else if (style == str::FloatStyle::generalTrim)
					style = str::FloatStyle::scientificTrim;
				else if (style == str::FloatStyle::generalShort)
					style = str::FloatStyle::scientificShort;
				else if (style == str::FloatStyle::fixedFull || style == str::FloatStyle::fixedShort || style == str::FloatStyle::fixedTrim) {
					hexFloat = false;
					radix = 16;
				}
			}

			/* decompose the float into its exponent and mantissa as a pure integer (the exponent must fit into a 32-bit float, as the type cannot have exponent outside of the safe-area) */
			int32_t flExponent = 0;
			uint64_t flMantissa = 0;
			if constexpr (Limits::digits < 64) {
				int exp = 0;
				flMantissa = uint64_t(std::frexp(num, &exp) * Type(uint64_t(0x01) << Limits::digits));
				flExponent = int32_t(exp);
			}
			else {
				int exp = 0;
				flMantissa = uint64_t(std::frexp(num, &exp) * Type(uint64_t(0x01) << 32) * Type(uint64_t(0x01) << 32));
				flExponent = int32_t(exp);
			}

			/* check if the value is null and print the null-representation as fast way out */
			if (flMantissa == 0) {
				/* produce the null-string */
				str::CodepointTo<str::CodeError::nothing>(sink, U'0', 1);
				if (style == str::FloatStyle::generalShort || style == str::FloatStyle::fixedShort)
					return;

				/* add the decimal point and chain of remaining nulls */
				if (style != str::FloatStyle::scientificShort) {
					str::CodepointTo<str::CodeError::nothing>(sink, U'.', 1);
					if (totalDigits <= 1 || style == str::FloatStyle::generalTrim || style == str::FloatStyle::fixedTrim || style == str::FloatStyle::scientificTrim)
						totalDigits = 2;
					str::CodepointTo<str::CodeError::nothing>(sink, U'0', size_t(totalDigits - 1));
				}

				/* check if an exponent needs to be added */
				if (style == str::FloatStyle::scientificShort || style == str::FloatStyle::scientificTrim || style == str::FloatStyle::scientificFull) {
					str::CodepointTo<str::CodeError::nothing>(sink, U"eE^^pPpP"[(upperCase ? 0x01 : 0x00) + (radix > 12 ? 0x02 : 0x00) + (hexFloat ? 0x04 : 0x00)], 1);
					str::CodepointTo<str::CodeError::nothing>(sink, U'+', 1);
					str::CodepointTo<str::CodeError::nothing>(sink, U'0', 2);
				}
				return;
			}

			/* check if a hex-string should be produced and dispatch the call to the handler */
			if (hexFloat) {
				detail::PrintHexFloat(sink, totalDigits, flExponent - Limits::digits, flMantissa, style, upperCase);
				return;
			}

			/* select the resolution to be used (add two additional data-packages for scratch-pad and imprecisions/accumulating errors,
			*	and make it dependent on the digits and rounding-digit, as well as an imprecision-correction for larger exponents) */
			uint32_t expBits = uint32_t(detail::BitsForNumber(uint64_t(detail::NumAbs(flExponent)))) * 2;
			uint32_t digitsBits = uint32_t(std::ceil(double(totalDigits + 1) * detail::LogBase2[radix]));
			uint32_t dataPackages = ((expBits + digitsBits + 31) / 32) + 2;
			if (dataPackages <= 4)
				detail::PrintNormalFloat<Type, 4>(sink, totalDigits, flExponent, flMantissa, style, radix, upperCase, 0);
			else if (dataPackages <= 8)
				detail::PrintNormalFloat<Type, 8>(sink, totalDigits, flExponent, flMantissa, style, radix, upperCase, 0);
			else if (dataPackages <= 16)
				detail::PrintNormalFloat<Type, 16>(sink, totalDigits, flExponent, flMantissa, style, radix, upperCase, 0);
			else if (dataPackages <= 32)
				detail::PrintNormalFloat<Type, 32>(sink, totalDigits, flExponent, flMantissa, style, radix, upperCase, 0);
			else if (dataPackages <= 64)
				detail::PrintNormalFloat<Type, 64>(sink, totalDigits, flExponent, flMantissa, style, radix, upperCase, 0);
			else if (dataPackages <= 128)
				detail::PrintNormalFloat<Type, 128>(sink, totalDigits, flExponent, flMantissa, style, radix, upperCase, 0);
			else
				detail::PrintNormalFloat<Type, 0>(sink, totalDigits, flExponent, flMantissa, style, radix, upperCase, dataPackages);
		}
	}

	/* print float with optional leading [-] for the given radix to the sink (use str::HexFloat-radix to print hex-floats) */
	constexpr void FloatTo(str::IsSink auto&& sink, const str::IsFloat auto& num, str::ArgsFloat args = {}) {
		using NumType = std::remove_cvref_t<decltype(num)>;

		/* check if a hex-float has been requested and ensure the radix is valid */
		bool hexFloat = (args.radix == str::HexFloat);
		if (hexFloat)
			args.radix = 16;
		else if (args.radix < str::MinRadix || args.radix > str::MaxRadix)
			args.radix = 10;
		bool addPrefix = (args.numStyle == str::NumStyle::lowerWithPrefix || args.numStyle == str::NumStyle::upperWithPrefix);
		bool upperCase = (args.numStyle == str::NumStyle::upper || args.numStyle == str::NumStyle::upperWithPrefix);
		detail::PrintFloat<NumType>(sink, num, args.fltStyle, uint32_t(args.radix), args.precision, addPrefix, upperCase, hexFloat);
	}

	/* write the float to an object of the given sink-type using str::FloatTo and return it */
	template <str::IsSink SinkType>
	constexpr SinkType Float(const str::IsFloat auto& num, const str::ArgsFloat& args = {}) {
		SinkType sink{};
		str::FloatTo(sink, num, args);
		return sink;
	}
}
