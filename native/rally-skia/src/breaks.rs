//! Where words, sentences, lines and characters as the reader sees them begin and end (Unicode's UAX 29 and UAX 14), asked of
//! ICU: the copy that Skia carries and shapes with, so nothing is added to the library. skia-safe binds no break iterator, so
//! ICU's C functions are declared here. Thai, Lao, Khmer, Burmese, Chinese and Japanese write no spaces between words; ICU finds
//! their words with dictionaries, which are in Skia's data.
//!
//! Places are characters (code points), as Racket counts them.
use std::ffi::{c_char, c_int, c_void, CString};

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Kind { Word, Sentence, Line, Grapheme }
impl Kind {
    pub fn of(n: c_int) -> Option<Kind> { [Kind::Word, Kind::Sentence, Kind::Line, Kind::Grapheme].get(usize::try_from(n).ok()?).copied() }
    /// ICU's UBreakIteratorType
    fn icu(self) -> c_int { match self { Kind::Grapheme => 0, Kind::Word => 1, Kind::Line => 2, Kind::Sentence => 3 } }
}

extern "C" {
    fn ubrk_openRules(rules: *const u16, rules_len: i32, text: *const u16, len: i32, parse_error: *mut c_void, status: *mut c_int) -> *mut c_void;
    fn ubrk_open(kind: c_int, locale: *const c_char, text: *const u16, len: i32, status: *mut c_int) -> *mut c_void;
    fn ubrk_close(it: *mut c_void);
    fn ubrk_first(it: *mut c_void) -> i32;
    fn ubrk_next(it: *mut c_void) -> i32;
    fn ubrk_getRuleStatus(it: *mut c_void) -> i32;
}
/// Skia's data has the rules for words, lines and characters, but none for sentences (Chrome asks for none). These are ICU 78's
/// own (icu4c/source/data/brkitr/rules/sent.txt, under ICU's licence, which Skia's notices carry), which ICU compiles from this text.
const SENTENCES: &str = r#"!!quoted_literals_only;
$CR        = [\p{Sentence_Break = CR}];
$LF        = [\p{Sentence_Break = LF}];
$Extend    = [\p{Sentence_Break = Extend}];
$Sep       = [\p{Sentence_Break = Sep}];
$Format    = [\p{Sentence_Break = Format}];
$Sp        = [\p{Sentence_Break = Sp}];
$Lower     = [\p{Sentence_Break = Lower}];
$Upper     = [\p{Sentence_Break = Upper}];
$OLetter   = [\p{Sentence_Break = OLetter}];
$Numeric   = [\p{Sentence_Break = Numeric}];
$ATerm     = [\p{Sentence_Break = ATerm}];
$SContinue = [\p{Sentence_Break = SContinue}];
$STerm     = [\p{Sentence_Break = STerm}];
$Close     = [\p{Sentence_Break = Close}];
$SpEx       = $Sp      ($Extend | $Format)*;
$LowerEx    = $Lower   ($Extend | $Format)*;
$UpperEx    = $Upper   ($Extend | $Format)*;
$OLetterEx  = $OLetter ($Extend | $Format)*;
$NumericEx  = $Numeric ($Extend | $Format)*;
$ATermEx    = $ATerm   ($Extend | $Format)*;
$SContinueEx= $SContinue ($Extend | $Format)*;
$STermEx    = $STerm   ($Extend | $Format)*;
$CloseEx    = $Close   ($Extend | $Format)*;
!!chain;
$CR $LF;
[^$Sep $CR $LF]? ($Extend | $Format)*;
$ATermEx $NumericEx;
($UpperEx | $LowerEx) $ATermEx $UpperEx;
$NotLettersEx = [^$OLetter $Upper $Lower $Sep $CR $LF $ATerm $STerm] ($Extend | $Format)*;
$ATermEx $CloseEx* $SpEx* $NotLettersEx* $Lower;
($STermEx | $ATermEx) $CloseEx* $SpEx* ($SContinueEx | $STermEx | $ATermEx);
($STermEx | $ATermEx) $CloseEx* $SpEx* ($Sep | $CR | $LF)?;
[[^$STerm $ATerm $Close $Sp $Sep $LF $CR $Format $Extend]{bof}] ($Extend | $Format | $Close | $Sp)* .;
[[^$STerm $ATerm $Close $Sp $Sep $LF $CR $Format $Extend]{bof}] ($Extend | $Format | $Close | $Sp)* ([$Sep $LF $CR {eof}] | $CR $LF){100};"#;
/// ICU's iterator, closed when it is let go of.
struct Iterator(*mut c_void);
impl Drop for Iterator { fn drop(&mut self) { unsafe { ubrk_close(self.0) } } }

/// The boundaries of a text, rising, 0 and its length among them, each with whether the stretch that ends there is a word
/// (letters, numbers, kana, ideographs) and not space or punctuation; that is false for every kind but Word. locale: as ICU
/// names them (th, ja_JP), or empty for none.
pub fn breaks(kind: Kind, text: &str, locale: &str) -> Result<Vec<(u32, bool)>, String> {
    // every character below U+0300 but a carriage return is one the reader sees by itself
    if kind == Kind::Grapheme && text.chars().all(|c| c < '\u{300}' && c != '\r') {
        return Ok((0..=text.chars().count() as u32).map(|at| (at, false)).collect())
    }
    let units: Vec<u16> = text.encode_utf16().collect();
    let len = i32::try_from(units.len()).map_err(|_| "a text too long for ICU")?;
    let locale = CString::new(locale).map_err(|_| "a locale with a NUL in it")?;
    let mut status: c_int = 0;
    let it = Iterator(unsafe {
        if kind == Kind::Sentence {
            let rules: Vec<u16> = SENTENCES.encode_utf16().collect();
            let mut parse_error = [0u64; 16];     // room for ICU's UParseError, which is 72 bytes
            ubrk_openRules(rules.as_ptr(), rules.len() as i32, units.as_ptr(), len, parse_error.as_mut_ptr().cast(), &mut status)
        } else {
            ubrk_open(kind.icu(), locale.as_ptr(), units.as_ptr(), len, &mut status)
        }
    });
    // above 0 is a failure; below it a warning, such as that the locale has no rules of its own
    if status > 0 || it.0.is_null() { return Err(format!("ICU gave no break iterator (status {status})")) }
    let mut out = Vec::new();
    // a character past U+FFFF is two units: the characters before a unit are counted as the units go by
    let (mut unit, mut chars) = (0usize, 0u32);
    let mut at = unsafe { ubrk_first(it.0) };
    while at >= 0 {
        for u in &units[unit..at as usize] { if !(0xDC00..0xE000).contains(u) { chars += 1 } }
        unit = at as usize;
        // rule statuses from 100 on are words: numbers, letters, kana, ideographs
        let word = kind == Kind::Word && unit > 0 && unsafe { ubrk_getRuleStatus(it.0) } >= 100;
        out.push((chars, word));
        at = unsafe { ubrk_next(it.0) };
    }
    Ok(out)
}
/// The characters of a text that one the reader sees starts at, and the text's length, rising.
pub fn graphemes(text: &str) -> Result<Vec<u32>, String> { Ok(breaks(Kind::Grapheme, text, "")?.into_iter().map(|b| b.0).collect()) }
