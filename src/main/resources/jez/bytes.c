// Bytes as text, in hexadecimal digits and in Base64. The arrays that these
// functions fill have room for the longest result.

#define BYTES(array) ((unsigned char *)((array) + 1))

void jez_bytes_from_text(const Text *text, Array *to) { memcpy(BYTES(to), text->bytes, (size_t)text->length); }

// Copies into an array with enough room.
void jez_bytes_copy(const Array *from, int32_t start, int32_t end, Array *to, int32_t at) { memcpy(BYTES(to) + at, BYTES(from) + start, (size_t)(end - start)); }

bool jez_bytes_are_text(const Array *from) { return is_utf8(BYTES(from), from->length); }

Text *jez_bytes_text(const Array *from) { return text_of((const char *)BYTES(from), from->length); }

Text *jez_bytes_hex(const Array *from) {
  static const char digits[] = "0123456789abcdef";
  const unsigned char *bytes = BYTES(from);
  int64_t length = (int64_t)from->length * 2;
  Text *result = new_text(length, length);
  for (int32_t i = 0; i < from->length; i++) {
    result->bytes[(int64_t)i * 2] = digits[bytes[i] >> 4];
    result->bytes[(int64_t)i * 2 + 1] = digits[bytes[i] & 15];
  }
  return result;
}

static int hex_digit(char c) {
  if (c >= '0' && c <= '9') return c - '0';
  if (c >= 'a' && c <= 'f') return c - 'a' + 10;
  return c >= 'A' && c <= 'F' ? c - 'A' + 10 : -1;
}

// Returns whether the text has only pairs of hexadecimal digits.
bool jez_bytes_from_hex(const Text *text, Array *to) {
  if (text->length % 2 != 0) return false;
  for (int32_t i = 0; i < text->length; i += 2) {
    int high = hex_digit(text->bytes[i]), low = hex_digit(text->bytes[i + 1]);
    if (high < 0 || low < 0) return false;
    BYTES(to)[i / 2] = (unsigned char)(high << 4 | low);
  }
  return true;
}

// Base64 as in RFC 4648. The form for URLs has '-' and '_', and no '=' at the end.
Text *jez_bytes_base64(const Array *from, bool is_for_url) {
  const char *digits = is_for_url ? "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
                                  : "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  const unsigned char *bytes = BYTES(from);
  int64_t size = from->length, rest = size % 3;
  int64_t length = is_for_url ? (size * 4 + 2) / 3 : (size + 2) / 3 * 4;
  Text *result = new_text(length, length);
  char *at = result->bytes;
  int64_t i = 0;
  for (; i < size - rest; i += 3) {
    uint32_t three = (uint32_t)bytes[i] << 16 | (uint32_t)bytes[i + 1] << 8 | bytes[i + 2];
    *at++ = digits[three >> 18];
    *at++ = digits[three >> 12 & 63];
    *at++ = digits[three >> 6 & 63];
    *at++ = digits[three & 63];
  }
  if (rest > 0) {
    uint32_t last = (uint32_t)bytes[i] << 16 | (rest == 2 ? (uint32_t)bytes[i + 1] << 8 : 0);
    *at++ = digits[last >> 18];
    *at++ = digits[last >> 12 & 63];
    if (rest == 2) *at++ = digits[last >> 6 & 63];
    if (!is_for_url)
      for (int64_t missing = rest; missing < 3; missing++) *at++ = '=';
  }
  return result;
}

static int base64_digit(char c) {
  if (c >= 'A' && c <= 'Z') return c - 'A';
  if (c >= 'a' && c <= 'z') return c - 'a' + 26;
  if (c >= '0' && c <= '9') return c - '0' + 52;
  return c == '+' || c == '-' ? 62 : c == '/' || c == '_' ? 63 : -1;
}

// Reads both forms, with or without '=' at the end. Returns the number of bytes, or -1.
int32_t jez_bytes_from_base64(const Text *text, Array *to) {
  int32_t length = text->length;
  if (length % 4 == 0)
    for (int i = 0; i < 2 && length > 0 && text->bytes[length - 1] == '='; i++) length--;
  if (length % 4 == 1) return -1;
  uint32_t found = 0;
  int32_t count = 0;
  for (int32_t i = 0; i < length; i++) {
    int digit = base64_digit(text->bytes[i]);
    if (digit < 0) return -1;
    found = found << 6 | (uint32_t)digit;
    if (i % 4 != 0) BYTES(to)[count++] = (unsigned char)(found >> (6 - i % 4 * 2));
  }
  // The bits that are left over have to be 0. Otherwise, several texts would stand for the same bytes.
  int unused = length % 4 == 2 ? 4 : length % 4 == 3 ? 2 : 0;
  return (found & ((1u << unused) - 1)) == 0 ? count : -1;
}
