# Changelog

## 0.1.0

- Parse phone numbers from text: country codes with `+` or an international prefix, national prefixes, punctuation, `tel:` URIs with `phone-context`, extensions, keypad letters, and digits from other scripts.
- Check numbers: `is_valid`, `is_valid_for_region`, `is_possible`, `number_type`, `region`.
- Format numbers as E.164, international, national and RFC 3966.
- Region and country code helpers, example numbers.
- libphonenumber metadata 9.0.46, compiled in at build time.
