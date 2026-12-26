// The arithmetic of 'Decimal': a whole number of up to 38 digits and how many of
// them stand behind the point. What fits in a 'Long' is calculated in 'library.jez'.
//
// A function that calculates returns whether there is a result, and keeps it for
// 'jez_decimal_high', 'jez_decimal_low' and 'jez_decimal_scale'.

enum { EXACT_DIGITS = 38, WIDE_WORDS = 8 };
typedef enum { HALF_EVEN, HALF_UP, HALF_DOWN, ROUND_UP, ROUND_DOWN, CEILING, FLOOR } ExactRounding;
typedef unsigned __int128 Exact;

// A number of 256 bits, with the lowest ones first.
typedef struct { uint32_t words[WIDE_WORDS]; } Wide;

static _Thread_local struct { int64_t high, low; int32_t scale; } exact_result;

int64_t jez_decimal_high(void) { return exact_result.high; }
int64_t jez_decimal_low(void) { return exact_result.low; }
int32_t jez_decimal_scale(void) { return exact_result.scale; }

static Exact exact_power(int32_t exponent) {
  static const uint64_t small[] = {1u, 10u, 100u, 1000u, 10000u, 100000u, 1000000u, 10000000u, 100000000u, 1000000000u, 10000000000u, 100000000000u, 1000000000000u, 10000000000000u, 100000000000000u, 1000000000000000u, 10000000000000000u, 100000000000000000u, 1000000000000000000u, 10000000000000000000u};
  return exponent < 20 ? small[exponent] : (Exact)small[19] * small[exponent - 19];
}

static Exact exact_size(int64_t high, int64_t low) {
  Exact value = (Exact)(uint64_t)high << 64 | (uint64_t)low;
  return high < 0 ? -value : value;
}

static bool exact_give(bool is_negative, Exact size, int32_t scale) {
  if (size >= exact_power(EXACT_DIGITS)) return false;
  Exact value = is_negative ? -size : size;
  exact_result.high = (int64_t)(uint64_t)(value >> 64);
  exact_result.low = (int64_t)(uint64_t)value;
  exact_result.scale = scale;
  return true;
}

static int32_t exact_digits(Exact value) {
  int32_t digits = 0;
  while (digits < EXACT_DIGITS && value >= exact_power(digits)) digits++;
  return digits;
}

static Wide wide_of(Exact value) {
  Wide result = {{0}};
  for (int i = 0; i < 4; i++) result.words[i] = (uint32_t)(value >> (32 * i));
  return result;
}

static bool wide_is_small(const Wide *value) { return (value->words[4] | value->words[5] | value->words[6] | value->words[7]) == 0; }

static Exact wide_low(const Wide *value) {
  return (Exact)value->words[3] << 96 | (Exact)value->words[2] << 64 | (Exact)value->words[1] << 32 | value->words[0];
}

static int wide_compare(const Wide *a, const Wide *b) {
  for (int i = WIDE_WORDS; i-- > 0;)
    if (a->words[i] != b->words[i]) return a->words[i] < b->words[i] ? -1 : 1;
  return 0;
}

// The product always fits, because no factors here have more than 77 digits together.
static Wide wide_times(const Wide *a, Exact b) {
  Wide result = {{0}};
  for (int i = 0; i < 4; i++) {
    uint64_t factor = (uint32_t)(b >> (32 * i)), carry = 0;
    for (int j = 0; i + j < WIDE_WORDS; j++) {
      carry += factor * a->words[j] + result.words[i + j];
      result.words[i + j] = (uint32_t)carry;
      carry >>= 32;
    }
  }
  return result;
}

static Wide wide_plus(const Wide *a, const Wide *b) {
  Wide result;
  uint64_t carry = 0;
  for (int i = 0; i < WIDE_WORDS; i++) {
    carry += (uint64_t)a->words[i] + b->words[i];
    result.words[i] = (uint32_t)carry;
    carry >>= 32;
  }
  return result;
}

static Wide wide_minus(const Wide *a, const Wide *b) {
  Wide result;
  int64_t borrow = 0;
  for (int i = 0; i < WIDE_WORDS; i++) {
    borrow += (int64_t)a->words[i] - b->words[i];
    result.words[i] = (uint32_t)borrow;
    borrow >>= 32;
  }
  return result;
}

static int wide_size(const Wide *value) {
  int size = WIDE_WORDS;
  while (size > 0 && value->words[size - 1] == 0) size--;
  return size;
}

// Knuth's algorithm D, in digits of 32 bits. 'b' is not 0.
static Wide wide_divide(const Wide *a, const Wide *b, Wide *rest) {
  Wide result = {{0}};
  *rest = *a;
  if (wide_is_small(a) && wide_is_small(b)) {
    Exact left = wide_low(a), right = wide_low(b);
    *rest = wide_of(left % right);
    return wide_of(left / right);
  }
  if (wide_compare(a, b) < 0) return result;
  int size = wide_size(b), length = wide_size(a);
  if (size == 1) {
    uint64_t carry = 0;
    for (int i = length; i-- > 0;) {
      carry = carry << 32 | a->words[i];
      result.words[i] = (uint32_t)(carry / b->words[0]);
      carry %= b->words[0];
    }
    *rest = wide_of(carry);
    return result;
  }
  // The highest bit of the divisor has to be 1.
  int shift = __builtin_clz(b->words[size - 1]);
  uint32_t left[WIDE_WORDS + 1], right[WIDE_WORDS];
  for (int i = 0; i < size; i++) right[i] = (uint32_t)(((uint64_t)b->words[i] << shift) | (i > 0 ? (uint64_t)b->words[i - 1] << shift >> 32 : 0));
  left[length] = (uint32_t)((uint64_t)a->words[length - 1] << shift >> 32);
  for (int i = 0; i < length; i++) left[i] = (uint32_t)(((uint64_t)a->words[i] << shift) | (i > 0 ? (uint64_t)a->words[i - 1] << shift >> 32 : 0));
  for (int at = length - size; at >= 0; at--) {
    uint64_t top = (uint64_t)left[at + size] << 32 | left[at + size - 1];
    uint64_t digit = top / right[size - 1], over = top % right[size - 1];
    while (digit >> 32 != 0 || digit * right[size - 2] > (over << 32 | left[at + size - 2])) {
      digit--;
      over += right[size - 1];
      if (over >> 32 != 0) break;
    }
    int64_t borrow = 0;
    uint64_t carry = 0;
    for (int i = 0; i < size; i++) {
      carry += digit * right[i];
      borrow += (int64_t)left[at + i] - (int64_t)(uint32_t)carry;
      left[at + i] = (uint32_t)borrow;
      borrow >>= 32;
      carry >>= 32;
    }
    borrow += (int64_t)left[at + size] - (int64_t)carry;
    left[at + size] = (uint32_t)borrow;
    if (borrow < 0) {
      digit--;
      carry = 0;
      for (int i = 0; i < size; i++) {
        carry += (uint64_t)left[at + i] + right[i];
        left[at + i] = (uint32_t)carry;
        carry >>= 32;
      }
      left[at + size] += (uint32_t)carry;
    }
    result.words[at] = (uint32_t)digit;
  }
  *rest = (Wide){{0}};
  for (int i = 0; i < size; i++) rest->words[i] = (uint32_t)((((uint64_t)left[i + 1] << 32 | left[i]) >> shift));
  return result;
}

// Whether a result gets larger by 1. 'rest' is what a division by 'by' left.
static bool exact_rounds_up(const Wide *rest, const Wide *by, bool is_odd, bool is_negative, ExactRounding rounding) {
  if (wide_size(rest) == 0) return false;
  switch (rounding) {
    case ROUND_UP: return true;
    case ROUND_DOWN: return false;
    case CEILING: return !is_negative;
    case FLOOR: return is_negative;
    default: break;
  }
  Wide twice = wide_plus(rest, rest);
  int half = wide_compare(&twice, by);
  return half > 0 || (half == 0 && (rounding == HALF_UP || (rounding == HALF_EVEN && is_odd)));
}

// 'a / b', rounded to a whole number. Returns whether it fits in 38 digits.
static bool exact_quotient(const Wide *a, const Wide *b, bool is_negative, ExactRounding rounding, Exact *result, bool *is_exact) {
  Wide rest, quotient = wide_divide(a, b, &rest);
  if (!wide_is_small(&quotient)) return false;
  *result = wide_low(&quotient);
  *is_exact = wide_size(&rest) == 0;
  if (*result >= exact_power(EXACT_DIGITS)) return false;
  if (exact_rounds_up(&rest, b, *result & 1, is_negative, rounding)) ++*result;
  return *result < exact_power(EXACT_DIGITS);
}

static Wide wide_power(int32_t exponent) {
  Wide one = wide_of(exact_power(exponent > EXACT_DIGITS ? EXACT_DIGITS : exponent));
  return exponent > EXACT_DIGITS ? wide_times(&one, exact_power(exponent - EXACT_DIGITS)) : one;
}

// Keeps as many digits behind the point as fit.
static bool exact_fit(bool is_negative, const Wide *size, int32_t scale) {
  int32_t dropped = scale > EXACT_DIGITS ? scale - EXACT_DIGITS : 0;
  if (dropped == 0 && wide_is_small(size) && exact_give(is_negative, wide_low(size), scale)) return true;
  for (; dropped <= scale; dropped++) {
    Wide by = wide_power(dropped);
    Exact result;
    bool is_exact;
    if (exact_quotient(size, &by, is_negative, HALF_EVEN, &result, &is_exact)) return exact_give(is_negative, result, scale - dropped);
  }
  return false;
}

static Wide exact_wide(Exact size, int32_t zeros) {
  Wide result = wide_of(size);
  return zeros == 0 ? result : wide_times(&result, exact_power(zeros));
}

bool jez_decimal_add(int64_t a_high, int64_t a_low, int32_t a_scale, int64_t b_high, int64_t b_low, int32_t b_scale) {
  int32_t scale = a_scale > b_scale ? a_scale : b_scale;
  Wide a = exact_wide(exact_size(a_high, a_low), scale - a_scale), b = exact_wide(exact_size(b_high, b_low), scale - b_scale);
  bool is_negative = a_high < 0;
  if (is_negative == (b_high < 0)) a = wide_plus(&a, &b);
  else if (wide_compare(&a, &b) >= 0) a = wide_minus(&a, &b);
  else {
    a = wide_minus(&b, &a);
    is_negative = !is_negative;
  }
  return exact_fit(is_negative, &a, scale);
}

bool jez_decimal_multiply(int64_t a_high, int64_t a_low, int32_t a_scale, int64_t b_high, int64_t b_low, int32_t b_scale) {
  Wide a = wide_of(exact_size(a_high, a_low));
  a = wide_times(&a, exact_size(b_high, b_low));
  return exact_fit((a_high < 0) != (b_high < 0), &a, a_scale + b_scale);
}

// Divides, with exactly 'places' digits behind the point. The divisor is not 0.
static bool exact_divide(Exact a, int32_t a_scale, Exact b, int32_t b_scale, int32_t places, bool is_negative, ExactRounding rounding, bool *is_exact) {
  int32_t zeros = places - a_scale + b_scale;
  *is_exact = true;
  if (a == 0) return exact_give(false, 0, places);
  // More digits than this don't fit in the result.
  if (zeros > 0 && exact_digits(a) + zeros > 2 * EXACT_DIGITS) return false;
  Wide left = wide_of(a), right = wide_of(b);
  if (zeros > 0) {
    if (zeros > EXACT_DIGITS) left = wide_times(&left, exact_power(zeros - EXACT_DIGITS));
    left = wide_times(&left, exact_power(zeros > EXACT_DIGITS ? EXACT_DIGITS : zeros));
  } else right = wide_times(&right, exact_power(-zeros));
  Exact result;
  return exact_quotient(&left, &right, is_negative, rounding, &result, is_exact) && exact_give(is_negative, result, places);
}

bool jez_decimal_divide_to(int64_t a_high, int64_t a_low, int32_t a_scale, int64_t b_high, int64_t b_low, int32_t b_scale, int32_t places, int32_t rounding) {
  bool is_exact;
  return exact_divide(exact_size(a_high, a_low), a_scale, exact_size(b_high, b_low), b_scale, places, (a_high < 0) != (b_high < 0), (ExactRounding)rounding, &is_exact);
}

// Keeps 38 digits if the result has no end. Otherwise it has no zeros at its end that 'a' and 'b' don't give a reason for.
bool jez_decimal_divide(int64_t a_high, int64_t a_low, int32_t a_scale, int64_t b_high, int64_t b_low, int32_t b_scale) {
  Exact a = exact_size(a_high, a_low), b = exact_size(b_high, b_low);
  bool is_negative = (a_high < 0) != (b_high < 0), is_exact;
  int32_t least = a_scale > b_scale ? a_scale - b_scale : 0;
  if (a == 0) return exact_give(false, 0, least);
  // The digits before the point are this many, or one more.
  int32_t whole = (exact_digits(a) - a_scale) - (exact_digits(b) - b_scale);
  int32_t places = whole > 0 ? EXACT_DIGITS - whole : EXACT_DIGITS;
  if (places < 0) return false;
  if (!exact_divide(a, a_scale, b, b_scale, places, is_negative, HALF_EVEN, &is_exact)) {
    if (--places < 0 || !exact_divide(a, a_scale, b, b_scale, places, is_negative, HALF_EVEN, &is_exact)) return false;
  }
  if (is_exact) {
    Exact size = exact_size(exact_result.high, exact_result.low);
    while (places > least && size % 10 == 0) {
      size /= 10;
      places--;
    }
    return exact_give(is_negative, size, places);
  }
  return true;
}

// What is left of a division. It has the sign of 'a', and always fits.
void jez_decimal_rest(int64_t a_high, int64_t a_low, int32_t a_scale, int64_t b_high, int64_t b_low, int32_t b_scale) {
  int32_t scale = a_scale > b_scale ? a_scale : b_scale;
  Wide a = exact_wide(exact_size(a_high, a_low), scale - a_scale), b = exact_wide(exact_size(b_high, b_low), scale - b_scale), rest;
  wide_divide(&a, &b, &rest);
  exact_give(a_high < 0, wide_low(&rest), scale);
}

int32_t jez_decimal_compare(int64_t a_high, int64_t a_low, int32_t a_scale, int64_t b_high, int64_t b_low, int32_t b_scale) {
  if ((a_high < 0) != (b_high < 0)) return a_high < 0 ? -1 : 1;
  int32_t scale = a_scale > b_scale ? a_scale : b_scale;
  Wide a = exact_wide(exact_size(a_high, a_low), scale - a_scale), b = exact_wide(exact_size(b_high, b_low), scale - b_scale);
  return a_high < 0 ? -wide_compare(&a, &b) : wide_compare(&a, &b);
}

// Below 0, 'places' stands for zeros before the point.
bool jez_decimal_round(int64_t high, int64_t low, int32_t scale, int32_t places, int32_t rounding) {
  if (places > EXACT_DIGITS) return false;
  if (places < -EXACT_DIGITS) places = -EXACT_DIGITS;
  Exact size = exact_size(high, low);
  int32_t dropped = scale - places;
  if (dropped <= 0) {
    Wide wide = exact_wide(size, -dropped);
    return wide_is_small(&wide) && exact_give(high < 0, wide_low(&wide), places);
  }
  Wide a = wide_of(size), by = wide_power(dropped);
  Exact result;
  bool is_exact;
  if (!exact_quotient(&a, &by, high < 0, (ExactRounding)rounding, &result, &is_exact)) return false;
  if (places >= 0) return exact_give(high < 0, result, places);
  a = exact_wide(result, -places);
  return wide_is_small(&a) && exact_give(high < 0, wide_low(&a), 0);
}

// Without the zeros at the end of the fraction.
void jez_decimal_trim(int64_t high, int64_t low, int32_t scale) {
  Exact size = exact_size(high, low);
  while (scale > 0 && size % 10 == 0) {
    size /= 10;
    scale--;
  }
  exact_give(high < 0, size, scale);
}

Text *jez_decimal_text(int64_t high, int64_t low, int32_t scale) {
  char bytes[EXACT_DIGITS + 4], *end = bytes + sizeof bytes, *at = end;
  Exact size = exact_size(high, low);
  for (int32_t digits = 0; digits <= scale || size > 0; digits++) {
    if (digits == scale && digits > 0) *--at = '.';
    // Most numbers are small, and dividing 64 bits is much faster.
    if (size >> 64 == 0) {
      uint64_t small = (uint64_t)size;
      *--at = (char)('0' + small % 10);
      size = small / 10;
    } else {
      *--at = (char)('0' + (int)(size % 10));
      size /= 10;
    }
  }
  if (high < 0) *--at = '-';
  return text_of(at, end - at);
}

// Reads '-12.50' or '1.5e3'. Returns 0, or 1 if this is not a number, or 2 if it needs more than 38 digits.
static int32_t exact_read(const char *at, int64_t length) {
  const char *end = at + length;
  bool is_negative = at < end && *at == '-';
  if (at < end && (*at == '-' || *at == '+')) at++;
  Exact size = 0;
  int64_t scale = 0, zeros = 0, exponent = 0;
  bool has_digits = false, has_point = false, is_long = false;
  for (; at < end; at++) {
    if (*at == '.' && !has_point) {
      has_point = true;
      continue;
    }
    if (*at < '0' || *at > '9') break;
    has_digits = true;
    if (has_point) scale++;
    // Zeros only count if another digit comes after them.
    if (*at == '0' && size != 0) {
      zeros++;
      continue;
    }
    if (*at == '0') continue;
    if (exact_digits(size) + zeros + 1 > EXACT_DIGITS) is_long = true;
    else size = size * exact_power((int32_t)zeros + 1) + (Exact)(*at - '0');
    zeros = 0;
  }
  if (!has_digits) return 1;
  if (at < end && (*at == 'e' || *at == 'E')) {
    at++;
    bool is_less = at < end && *at == '-';
    if (at < end && (*at == '-' || *at == '+')) at++;
    if (at == end) return 1;
    for (; at < end && *at >= '0' && *at <= '9'; at++)
      if (exponent < 1000000000000) exponent = exponent * 10 + (*at - '0');
    if (is_less) exponent = -exponent;
  }
  if (at < end) return 1;
  if (is_long) return 2;
  scale -= exponent;
  if (size == 0) {
    exact_give(false, 0, scale < 0 ? 0 : scale > EXACT_DIGITS ? EXACT_DIGITS : (int32_t)scale);
    return 0;
  }
  // Drops zeros that don't fit, and writes the others out.
  while (zeros > 0 && (scale > EXACT_DIGITS || (scale > 0 && exact_digits(size) + zeros > EXACT_DIGITS))) {
    zeros--;
    scale--;
  }
  if (scale < 0) {
    zeros -= scale;
    scale = 0;
  }
  if (scale > EXACT_DIGITS || exact_digits(size) + zeros > EXACT_DIGITS) return 2;
  exact_give(is_negative, size * exact_power((int32_t)zeros), (int32_t)scale);
  return 0;
}

int32_t jez_decimal_read(const Text *text) { return exact_read(text->bytes, text->length); }

int32_t jez_view_decimal_read(const Text *text, int32_t start, int32_t end) { return exact_read(text->bytes + start, end - start); }
