#include <ctype.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <uchar.h>

#define FNV_32_PRIME 0x1000193U
#define FNV_32_OFFSET_BASIS 0x811c9dc5U

#define TOP_CHAR INPUT_STREAM[INPTR]
#define PEEK_CHAR INPUT_STREAM[INPTR + 1]
#define PEEK_LOWER tolower (PEEK_CHAR)

#define NUM_TOKEN_SLOTS (1 << 14)

#define Token                                                                 \
  struct                                                                      \
  {                                                                           \
    int toktype;                                                              \
    const Value_t *lexeme;                                                    \
  }

#define Symbol                                                                \
  struct                                                                      \
  {                                                                           \
    const char *key;                                                          \
    const Value_t value;                                                      \
    bool reserved;                                                            \
  }

#define Value                                                                 \
  struct                                                                      \
  {                                                                           \
    enum                                                                      \
    {                                                                         \
      VAL_String,                                                             \
      VAL_Integer,                                                            \
      VAL_Real,                                                               \
      VAL_Char,                                                               \
      VAL_Id,                                                                 \
    } type;                                                                   \
    union                                                                     \
    {                                                                         \
      intmax_t as_integer;                                                    \
      double as_real;                                                         \
      const char32_t *as_string;                                              \
      char32_t as_char;                                                       \
      const char *as_ident;                                                   \
      Keyword_t as_kw;                                                        \
    };                                                                        \
  }

typedef Value Value_t;
typedef Token Token_t;
typedef Symbol Symbol_t;

static Token_t *TOKEN_STREAM = NULL;
static Symbol_t *SYMBOL_TABLE = NULL;
static const char *INPUT_STREAM = NULL;

static unsigned INLEN = 0;
static unsigned SYMSZ = 0;
static unsigned TSPTR = 0;
static unsigned INPTR = 0;

static inline uint32_t
fnv1a_hash32 (const char *sym)
{
  uint32_t h = FNV_32_OFFSET_BASIS;
  char c = 0;

  while ((c = *sym++))
    {
      h ^= c;
      h *= FNV_32_PRIME;
    }

  return h % SYMSZE;
}

static inline void
insert_str_token (const char32_t *lexeme)
{
  TOKEN_STREAM[TSPTR].toktype = TOK_String;
  TOKEN_STREAM[TSPTR].lexeme.as_string = lexeme;
  TSPTR++;
}

static inline void
insert_int_token (intmax_t lexeme)
{
  TOKEN_STREAM[TSPTR].toktype = TOK_Integer;
  TOKEN_STREAM[TSPTR].lexeme.as_integer = lexeme;
  TSPTR++;
}

static inline void
insert_char_token (char32_t lexeme)
{
  TOKEN_STREAM[TSPTR].toktype = TOK_Char;
  TOKEN_STREAM[TSPTR].lexeme.as_char = lexeme;
  TSPTR++;
}

static inline void
insert_real_token (double lexeme)
{
  TOKEN_STREAM[TSPTR].toktype = TOK_Real;
  TOKEN_STREAM[TSPTR].lexeme.as_real = lexeme;
  TSPTR++;
}

static inline void
insert_ident_token (const char *lexeme)
{
  TOKEN_STREAM[TSPTR].toktype = TOK_Ident;
  TOKEN_STREAM[TSPTR].lexeme.as_ident = lexeme;
  TSPTR++;
}

static inline void
insert_kw_token (Keyword_t lexeme)
{
  TOKEN_STREAM[TSPTR].toktype = TOK_Keyword;
  TOKEN_STREAM[TSPTR].lexeme.as_kw = lexeme;
  TSPTR++;
}

static inline void
insert_typed_token (int toktype)
{
  TOKEN_STREAM[TSPTR].toktype == toktype;
  TSPTR++;
}

static inline const char *
lex_ident (void)
{
  const char *ident = calloc (32, sizeof (char));
  size_t len = 0, cap = 32;

  while (isalnum (TOP_CHAR) || TOP_CHAR == '_')
    {
      if (len + 1 >= cap)
        {
          cap *= 2;
          ident = realloc (ident, cap);
        }
      ident[len++] = TOP_CHAR;
      INPTR++;
    }

  ident[len] = '\0';
  return ident;
}

static inline intmax_t
lex_hex (void)
{
  char buf[128] = { 0 };
  size_t len = 0;

  while (isxdigit (TOP_CHAR))
    {
      buf[len++] = TOP_CHAR;
      INPTR++;
    }

  return strtoimax (&buf[0], NULL, 16);
}

static inline intmax_t
lex_oct (void)
{
  char buf[128] = { 0 };
  size_t len = 0;

  while (isodigit (TOP_CHAR))
    {
      buf[len++] = TOP_CHAR;
      INPTR++;
    }

  return strtoimax (&buf[0], NULL, 8);
}

static inline intmax_t
lex_bin (void)
{
  char buf[128] = { 0 };
  size_t len = 0;

  while (TOP_CHAR == '1' || TOP_CHAR == '0')
    {
      buf[len++] = TOP_CHAR;
      INPTR++;
    }

  return strtoimax (&buf[0], NULL, 2);
}

static inline const char *
lex_number (void)
{
  const char *num = calloc (256, sizeof (char));
  size_t len = 0;

  while (isdigit (TOP_CHAR) || TOP_CHAR == '.' || TOP_CHAR == 'e'
         || TOP_CHAR == 'E')
    {
      num[len++] = TOP_CHAR;
      INPTR++;
    }

  num[len] = '\0';
  return num;
}

static inline char32_t
lex_char (void)
{
  char buf[32] = { 0 };
  size_t len = 0;

  while (PEEK_CHAR != '\'')
    {
      buf[len++] = TOP_CHAR;
      INPTR++;
    }

  if (len <= 2)
    return buf[0];
  else
    return handle_escapes (&buf[0], len);
}

static inline const char32_t *
lex_string (void)
{
  const char32_t *str = calloc (128, sizeof (char32_t));
  size_t len = 0, cap = 128;

  while (PEEK_CHAR != '"')
    {
      if (len + 1 >= cap)
        {
          cap *= 2;
          str = realloc (str, cap * sizeof (char32_t));
        }
      if (TOP_CHAR == '\\')
        {
          char escape_seq[32] = { 0 };
          size_t elen = 2;
          escape_seq[0] = '\\';
          if (PEEK_LOWER == 'x')
            {
              escape_seq[1] = 'x';
              INPTR += 2;
              while (isxdigit (TOP_CHAR))
                {
                  escape_seq[elen++] = TOP_CHAR;
                  INPTR++;
                }
            }
          else if (PEEK_LOWER == 'u')
            {
              escape_seq[1] = 'u';
              INPTR += 2;
              while (isxdigit (TOP_CHAR))
                {
                  escape_seq[elen++] = TOP_CHAR;
                  INPTR++;
                }
            }
          else
            {
              INPTR++;
              escape_seq[1] = TOP_CHAR;
              INPTR++;
            }

          str[len++] = handle_escapes (&escape_seq[0], elen);
        }
      else
        {
          str[len++] = TOP_CHAR;
          INPTR++;
        }
    }

  return str;
}

void
cleanup_scanner (void)
{
  free (TOKEN_STREAM);
  free (INPUT_STREAM);
  free (SYMBOL_TABLE);
}

void
scan_program (void)
{
  atexit (cleanup_scanner);

  TOKEN_STREAM = calloc (NUM_TOKEN_SLOTS, sizeof (Token_t));
  init_symtbl (&SYMBOL_TABLE, &SYMSZ);
  handle_input (&INPUT_STREAM, &INLEN);

  TSPTR = 0;
  INPTR = 0;

  while (INPTR < INLEN && TOP_CHAR)
    {
      unsigned old_inptr = INPTR;
      while (isblank (TOP_CHAR))
        INPTR++;

      if (old_inptr < INPTR)
        insert_typed_token (TOK_Whitespace);

      if (isalpha (TOP_CHAR) || TOP_CHAR == '_')
        {
          const char *lexeme = lex_ident ();
          uint32_t h = fnv1a_hash32 (lexeme);
          if (SYMBOL_TABLE[h].reserved)
            insert_kw_token (SYMBOL_TABLE[h].value.as_kw);
          else if (SYMBOL_TABLE[h].key != NULL)
            {
              insert_ident_token (SYMBOL_TABLE[h].value.as_ident);
              free (lexeme);
            }
          else
            {
              SYMBOL_TABLE[h].key = lexeme;
              SYMBOL_TABLE[h].value.as_ident = NULL;
              SYMBOL_TABLE[h].reserved = false;
              insert_ident_token (lexeme);
            }
        }
      else if (isdigit (TOP_CHAR))
        {
          if (PEEK_LOWER == 'x')
            {
              INPTR += 2;
              intmax_t lexeme = lex_hex ();
              insert_int_token (lexeme);
            }
          else if (PEEK_LOWER == 'o')
            {
              INPTR += 2;
              intmax_t lexeme = lex_oct ();
              insert_int_token (lexeme);
            }
          else if (PEEK_LOWER == 'b')
            {
              INPTR += 2;
              intmax_t lexeme = lex_bin ();
              insert_int_token (lexeme);
            }
          else
            {
              const char *lexeme = lex_number ();
              if (strchr (lexeme, '.') || strchr (lexeme, 'e')
                  || strchr (lexeme, 'E'))
                {
                  const double lexeme = strtod (lexeme, NULL);
                  insert_real_token (lexeme);
                }
              else
                {
                  intmax_t lexeme = strtoimax (lexeme, NULL, 10);
                  insert_int_token (lexeme);
                }
              free (lexeme);
            }
        }
      else if (TOP_CHAR == '\'')
        {
          INPTR++;
          char32_t lexeme = lex_char ();
          INPTR++;
          insert_char_token (lexeme);
        }
      else if (TOP_CHAR == '"')
        {
          INPTR++;
          const char32_t *lexeme = lex_string ();
          INPTR++;
          uint32_t h = fnv1a_hash32 ((const char *)lexeme);

          if (SYMBOL_TALBE[h].key == NULL)
            {
              SYMBOL_TABLE[h].key = (const char *)lexeme;
              SYMBOL_TABLE[h].value.as_string = lexeme;
              SYMBOL_TABLE[h].reserved = false;
              insert_str_token (lexeme);
            }
          else
            {
              insert_str_token (SYMBOL_TABLE[h].value.as_string);
              free (lexeme);
            }
        }
      else if (ispunct (TOP_CHAR))
        {
          bool dubskip = false;
          switch (TOP_CHAR)
            {
            case '{':
              insert_typed_token (TOK_LCurly);
              break;
            case '}':
              insert_typed_token (TOK_RCurly);
              break;
            case '(':
              insert_typed_token (TOK_LParen);
              break;
            case ')':
              insert_typed_token (TOK_RParen);
              break;
            case '[':
              insert_typed_token (TOK_LBrack);
              break;
            case ']':
              insert_typed_token (TOK_RBrack);
              break;
            case ';':
              insert_typed_token (TOK_Semicolon);
              break;
            case ',':
              insert_typed_token (TOK_Comma);
              break;
            case '*':
              insert_typed_token (TOK_Asterisk);
              break;
            case ':':
              insert_typed_token (TOK_Colon);
              break;
            case '.':
              insert_typed_token (TOK_Period);
              break;
            case '?':
              insert_typed_token (TOK_QMark);
              break;
            case '&':
              if (PEEK_CHAR == '&')
                {
                  dupskip = true;
                  insert_typed_token (TOK_DoubleAmpersand);
                }
              else
                insert_typed_token (TOK_Ampersand);
              break;
            case '|':
              if (PEEK_CHAR == '|')
                {
                  dubskip = true;
                  insert_typed_token (TOK_DoubleBar);
                }
              else
                insert_typed_token (TOK_Bar);
              break;
            case '+':
              if (PEEK_CHAR == '+')
                {
                  dubskip = true;
                  insert_typed_token (TOK_DoublePlus);
                }
              else
                insert_typed_token (TOK_Plus);
              break;
            case '-':
              if (PEEK_CHAR == '-')
                {
                  dubskip = true;
                  insert_typed_token (TOK_DoubleDash);
                }
              else if (PEEK_CHAR == '>')
                {
                  dupskip = true;
                  insert_typed_token (TOK_DashRAngle);
                }
              else
                insert_typed_token (TOK_Dash);
              break;
            case '>':
              if (PEEK_CHAR == '=')
                {
                  dupskip = true;
                  insert_typed_token (TOK_RAngleEqual);
                }
              else if (PEEK_CHAR == '>')
                {
                  dupskip = true;
                  insert_typed_token (TOK_DoubleRAngle);
                }
              else
                insert_typed_token (TOK_RAngle);
              break;
            case '<':
              if (PEEK_CHAR == '=')
                {
                  dupskip = true;
                  insert_typed_token (TOK_LAngleEqual);
                }
              else if (PEEK_CHAR == '<')
                {
                  dupskip = true;
                  insert_typed_token (TOK_DoubleLAngle);
                }
              else
                insert_typed_token (TOK_LAngle);
              break;
            case '=':
              if (PEEK_CHAR == '=')
                {
                  dupskip = true;
                  insert_typed_token (TOK_DoubleEqual);
                }
              else
                insert_typed_token (TOK_Equal);
              break;
            case '!':
              if (PEEK_CHAR == '=')
                {
                  dubskip = true;
                  insert_typed_token (TOK_BangEqual);
                }
              else
                insert_typed_token (TOK_Bang);
              break;
            case '~':
              insert_typed_token (TOK_Tilde);
              break;
            case '/':
              insert_typed_token (TOK_Solidus);
              break;
            case '%':
              insert_typed_token (TOK_PcntSign);
              break;
            case '^':
              insert_typed_token (TOK_Caret);
              break;
            default:
              break;
            }

          INPTR += dubskip ? 2 : 1;
        }
    }
}
