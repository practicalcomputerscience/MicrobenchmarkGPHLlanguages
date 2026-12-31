# lines_of_source_code_count.pl
#
# 2025-05-13/14/15/19/21/27/29, 2025-06-01/02/03/06/15/18/27,
# 2025-07-08/12/14, 2025-10-29, 2025-11-16/21/29, 2025-12-31
# 2026-01-03a/06/09/13/15/18/21/24, 2026-02-05/08/11/12/16
# 2026-03-29, 2026-05-03/11, 2026-05-17/19/21/29/30, 2026-06-11/18/19/23/28,
# 2026-07-01/05/08/12/16/19/20/24/28
# 2026-12-03
# 2026-12-09: Koka added; star_bwdslash_detected corrected into star_fwdslash_detected
# 2026-12-13/16/24/31
#
#
#
# run on Ubuntu 24 LTS: $ perl lines_of_source_code_count.pl random_bitstring_and_flexible_password_generator.<...>
#                       $ perl lines_of_source_code_count.pl RandomBitstringAndFlexiblePasswordGenerator.hx
#
#
# $ perl --version
# This is perl 5, version 38, subversion 2 (v5.38.2) built for x86_64-linux-gnu-thread-multi

use warnings;
use strict;

my $file = $ARGV[0];
open( FILE, "$file" ) || die "cannot open $file!\n";

my $line_count = 0;
my $source_code_line_count = 0;

my $line_empty = 0;
my $line_cmt_fwdslash_dbl = 0;
my $line_cmt_hash = 0;
my $line_cmt_minus_dbl = 0;  # --
my $line_cmt_ML_style = 0;  # (*...*)
my $line_cmt_Lisp_style = 0;
my $line_cmt_Basic_style = 0;
my $line_cmt_Mercury_style = 0;  # %
my $line_cmt_Fortran_style = 0;  # !
my $line_cmt_COBOL_style = 0;    # *>
my $line_cmt_Smalltalk_style = 0;   # "...": only these kind of comments are allowed (no block comments)
                                     # and no mixing within the same line with source code!!
my $line_cmt_Forth_style = 0;    # \
my $line_cmt_J_style = 0;        # NB.
my $line_cmt_APL_style = 0;        # ⍝

my $fwdslash_star_detected = 0;              # 0 is false --> use strict prevents using true or false
my $star_fwdslash_detected = 0;              # 0 is false
my $triple_dbl_quote_detected = 0;           # 0 is false
my $bracket_star_detected = 0;               # 0 is false
my $star_bracket_detected = 0;               # 0 is false
my $less_than_hash_detected = 0;             # 0 is false
my $hash_greater_than_detected = 0;          # 0 is false
my $hash_bar_detected = 0;                   # 0 is false
my $bar_hash_detected = 0;                   # 0 is false
my $fwdslash_singlequote_detected = 0;       # 0 is false
my $singlequote_fwdslash_detected = 0;       # 0 is false
my $doubleminus_squarebracket_detected = 0;  # 0 is false
my $doublesquarebracket_detected = 0;        # 0 is false
my $hash_equal_detected = 0;                 # 0 is false
my $equal_hash_detected = 0;                 # 0 is false
my $hash_bracket_detected = 0;               # 0 is false
my $bracket_hash_detected = 0;               # 0 is false
my $equal_begin_detected = 0;                # 0 is false
my $equal_end_detected = 0;                  # 0 is false
my $curly_minus_detected = 0;                # 0 is false
my $minus_curly_detected = 0;                # 0 is false


my $language_ext = $file;


# language group without block comments:
my @lang_grp1  = ("rs", "pl", "mojo", "roc", "adb", "zig", "inko", "cr", "gleam", "f90", "e", "coffee", "cob", "bal", "tcl", "factor", "fs", "awk", "ijs", "apl");
my @lang_grp16 = ("hy");  # similar to Python, @lang_grp3: "document strings"


# language groups with block comments:
my @lang_grp2 = ("go", "scala", "swift", "v", "c", "c3", "kt", "chpl", "cs", "odin", "cpp", "d",
                 "groovy", "dart", "php", "ts", "ts_wasm", "hx", "java", "pike", "dylan", "kk", "goose", "pony");
my @lang_grp3 = ("py");
my @lang_grp4 = ("ml", "sml", "mod", "m3", "obn");
my @lang_grp5 = ("ps");
my @lang_grp6 = ("clj");
my @lang_grp7 = ("lisp", "rkt", "scm");
my @lang_grp8 = ("bas");
my @lang_grp9 = ("lua");
my @lang_grp10 = ("m", "P", "pi");  # single line comment: %, block comments: /* ... */; m without block comments
my @lang_grp11 = ("jl");
my @lang_grp12 = ("nim");
my @lang_grp13 = ("rb");
my @lang_grp14 = ("st");  # Smalltalk
my @lang_grp15 = ("curry", "hs", "purs");  # Haskell style with {-..-} group comments and -- comments
my @lang_grp17 = ("pp");  # Free Pascal with (*..*) group comments and // Delphi style comments
my $line_of_block_comment2 = 0;
my $line_of_block_comment3 = 0;
my $line_of_block_comment4 = 0;
my $line_of_block_comment5 = 0;
my $line_of_block_comment6 = 0;
my $line_of_block_comment7 = 0;
my $line_of_block_comment8 = 0;
my $line_of_block_comment9 = 0;
my $line_of_block_comment11 = 0;
my $line_of_block_comment12 = 0;
my $line_of_block_comment13 = 0;
# reserved for Smalltalk
my $line_of_block_comment15 = 0;
my $line_of_simple_doc_string = 0;


$language_ext =~ s/^[\w\-]+\.//;  # 2026-06-28
print "language = ", $language_ext, "\n";


if ( grep(/^$language_ext$/, @lang_grp1)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    # case: empty line or line with white spaces:
    if ($_ =~ /^\s*$/) {
      $line_empty += 1;
    } else {

      # case: // with optionally leading white spaces: Rust, Zig, Gleam, Ballerina
      if ($_ =~ /^\s*\/\//) {
        $line_cmt_fwdslash_dbl += 1;
      } else {

        # case: # with optionally leading white spaces: Perl, Mojo, Roc, Inko, CoffeeScript
        if ($_ =~ /^\s*#/) {
          $line_cmt_hash += 1;
        } else {

          # case: -- with optionally leading white spaces: Ada
          if ($_ =~ /^\s*--/) {
            $line_cmt_minus_dbl += 1;
          } else {

            # case: ! with optionally leading white spaces: Fortran, Factor
            if ($_ =~ /^\s*\!/) {
              $line_cmt_Fortran_style += 1;
            } else {

              # case: >* with optionally leading white spaces: COBOL
              if ($_ =~ /^\s*\>\*/) {
                $line_cmt_COBOL_style += 1;
              } else {

                # case: \ with optionally leading white spaces: GForth
                if ($_ =~ /^\s*\\/) {
                  $line_cmt_Forth_style += 1;
                } else {

                  # case: NB. with optionally leading white spaces: J
                  if ($_ =~ /^\s*NB\./) {
                    $line_cmt_J_style += 1;
                  } else {

                    # case: ⍝ with optionally leading white spaces: APL
                    if ($_ =~ /^\s*⍝/) {
                      $line_cmt_APL_style += 1;
                    } else {
                      $source_code_line_count += 1;
                    }
                  }
                }
              }
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp2)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($fwdslash_star_detected) {
      $line_of_block_comment2 += 1;
    }

    # at the moment, only caring about:
    #   beginning /*: with potentially leading white spaces and any kind of stuff beyond /*..
    #   ending    */: with potentially any kind of stuff before ..*/ and potentially trailing white spaces
    if ($_ =~ /^\s*\/\*/ and not $fwdslash_star_detected) {
      $fwdslash_star_detected = 1;
      $star_fwdslash_detected = 0;
      print "  fwdslash_star_detected", "\n";
      $line_of_block_comment2 += 1;
    } else {
      if ($_ =~ /\*\/\s*$/ and $fwdslash_star_detected) {
        $fwdslash_star_detected = 0;
        $star_fwdslash_detected = 1;
        print "  star_fwdslash_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $fwdslash_star_detected) {
          $line_empty += 1;
        } else {
          # case: // with optionally leading white spaces:
          if ($_ =~ /^\s*\/\// and not $fwdslash_star_detected) {
            $line_cmt_fwdslash_dbl += 1;
          } else {
            if (not $fwdslash_star_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp3)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($triple_dbl_quote_detected) {
      $line_of_block_comment3 += 1;
    }

    # at the moment, only caring about:
    #   beginning /*: with potentially leading white spaces and any kind of stuff beyond /*..
    #   ending    */: with potentially any kind of stuff before ..*/ and potentially trailing white spaces
    if ($_ =~ /^\s*"""/ and not $triple_dbl_quote_detected) {
      $triple_dbl_quote_detected = 1;
      print "  triple_dbl_quote_detected", "\n";
      $line_of_block_comment3 += 1;
    } else {
      if ($_ =~ /"""\s*$/ and $triple_dbl_quote_detected) {
        $triple_dbl_quote_detected = 0;
        print "  triple_dbl_quote_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $triple_dbl_quote_detected) {
          $line_empty += 1;
        } else {
          # case: # with optionally leading white spaces:
          if ($_ =~ /^\s*#/ and not $triple_dbl_quote_detected) {
            $line_cmt_hash += 1;
          } else {
            if (not $triple_dbl_quote_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp4)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($bracket_star_detected) {
      $line_of_block_comment4 += 1;
    }

    # (*..*): with potentially leading and trailing white spaces and any kind of stuff in between
    if ($_ =~ /^\s*\(\*.*\*\)\s*$/ and not $bracket_star_detected) {
      $line_cmt_ML_style += 1;
      # 2026-05-29: this match is counting correctly!
    } else {
      if ($_ =~ /^\s*\(\*\s*$/ and not $bracket_star_detected) {
        # 2026-05-29: /^\s*\(\*\s*$/ => potential solution for correct block comment counting?
        #             => only extra marker lines to start/stop a comment block?
        $bracket_star_detected = 1;
        $star_bracket_detected = 0;
        print "  bracket_star_detected", "\n";
        $line_of_block_comment4 += 1;
      } else {
        if ($_ =~ /^\s*\*\)\s*$/ and $bracket_star_detected) {
          $bracket_star_detected = 0;
          $star_bracket_detected = 1;
          print "  star_bracket_detected", "\n";
        } else {
          # case: solo empty line or solo line with white spaces:
          if ($_ =~ /^\s*$/ and not $bracket_star_detected) {
            $line_empty += 1;
          } else {
            if (not $bracket_star_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp5)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($less_than_hash_detected) {
      $line_of_block_comment5 += 1;
    }

    # at the moment, only caring about:
    #   beginning /*: with potentially leading white spaces and any kind of stuff beyond /*..
    #   ending    */: with potentially any kind of stuff before ..*/ and potentially trailing white spaces
    if ($_ =~ /^\s*\<\#/ and not $less_than_hash_detected) {
      $less_than_hash_detected = 1;
      print "  less_than_hash_detected", "\n";
      $line_of_block_comment5 += 1;
    } else {
      if ($_ =~ /\#\>\s*$/ and $less_than_hash_detected) {
        $less_than_hash_detected = 0;
        print "  hash_greater_than_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $less_than_hash_detected) {
          $line_empty += 1;
        } else {
          # case: # with optionally leading white spaces:
          if ($_ =~ /^\s*#/ and not $less_than_hash_detected) {
            $line_cmt_hash += 1;
          } else {
            if (not $less_than_hash_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp6)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    # case: empty line or line with white spaces:
    if ($_ =~ /^\s*$/) {
      $line_empty += 1;
    } else {

      # case: ; with optionally leading white spaces: Clojure
      if ($_ =~ /^\s*;/) {
        $line_cmt_Lisp_style += 1;
      } else {
        $source_code_line_count += 1;
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp7)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($hash_bar_detected) {
      $line_of_block_comment7 += 1;
    }

    # at the moment, only caring about:
    #   beginning #|: with potentially leading white spaces and any kind of stuff beyond /*..
    #   ending    |#: with potentially any kind of stuff before ..*/ and potentially trailing white spaces
    if ($_ =~ /^\s*\#\|/ and not $hash_bar_detected) {
      $hash_bar_detected = 1;
      $bar_hash_detected = 0;
      print "  hash_bar_detected", "\n";
      $line_of_block_comment7 += 1;
    } else {
      if ($_ =~ /\|\#\s*$/ and $hash_bar_detected) {
        $hash_bar_detected = 0;
        $bar_hash_detected = 1;
        print "  bar_hash_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $hash_bar_detected) {
          $line_empty += 1;
        } else {
          # case: ; with optionally leading white spaces:
          if ($_ =~ /^\s*\;/ and not $hash_bar_detected) {
            $line_cmt_Lisp_style += 1;
          } else {
            if (not $hash_bar_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp8)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($fwdslash_singlequote_detected) {
      $line_of_block_comment8 += 1;
    }

    # at the moment, only caring about:
    #   beginning /': with potentially leading white spaces and any kind of stuff beyond /'..
    #   ending    '/: with potentially any kind of stuff before ..'/ and potentially trailing white spaces
    if ($_ =~ /^\s*\/\'/ and not $fwdslash_singlequote_detected) {
      $fwdslash_singlequote_detected = 1;
      $singlequote_fwdslash_detected = 0;
      print "  fwdslash_singlequote_detected", "\n";
      $line_of_block_comment8 += 1;
    } else {
      if ($_ =~ /\'\/\s*$/ and $fwdslash_singlequote_detected) {
        $fwdslash_singlequote_detected = 0;
        $singlequote_fwdslash_detected = 1;
        print "  singlequote_fwdslash_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $fwdslash_singlequote_detected) {
          $line_empty += 1;
        } else {
          # case: ' with optionally leading white spaces:
          if ($_ =~ /^\s*\'/ and not $fwdslash_singlequote_detected) {
            $line_cmt_Basic_style += 1;
          } else {
            if (not $fwdslash_singlequote_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp9)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($doubleminus_squarebracket_detected) {
      $line_of_block_comment9 += 1;
    }

    # at the moment, only caring about:
    #   beginning --[[: with potentially leading white spaces and any kind of stuff beyond --[[..
    #   ending      ]]: with potentially any kind of stuff before ..]] and potentially trailing white spaces
    if ($_ =~ /^\s*\-\-\[\[/ and not $doubleminus_squarebracket_detected) {
      $doubleminus_squarebracket_detected = 1;
      $doublesquarebracket_detected = 0;
      print "  doubleminus_squarebracket_detected", "\n";
      $line_of_block_comment9 += 1;
    } else {
      if ($_ =~ /\]\]\s*$/ and $doubleminus_squarebracket_detected) {
        $doubleminus_squarebracket_detected = 0;
        $doublesquarebracket_detected = 1;
        print "  doublesquarebracket_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $doubleminus_squarebracket_detected) {
          $line_empty += 1;
        } else {
          # case: -- with optionally leading white spaces:
          if ($_ =~ /^\s*\-\-/ and not $doubleminus_squarebracket_detected) {
            $line_cmt_minus_dbl += 1;
          } else {
            if (not $doubleminus_squarebracket_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp10)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($fwdslash_star_detected) {
      $line_of_block_comment2 += 1;
    }

    # at the moment, only caring about:
    #   beginning /*: with potentially leading white spaces and any kind of stuff beyond /*..
    #   ending    */: with potentially any kind of stuff before ..*/ and potentially trailing white spaces
    if ($_ =~ /^\s*\/\*/ and not $fwdslash_star_detected) {
      $fwdslash_star_detected = 1;
      $star_fwdslash_detected = 0;
      print "  fwdslash_star_detected", "\n";
      $line_of_block_comment2 += 1;
    } else {
      if ($_ =~ /\*\/\s*$/ and $fwdslash_star_detected) {
        $fwdslash_star_detected = 0;
        $star_fwdslash_detected = 1;
        print "  star_fwdslash_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $fwdslash_star_detected) {
          $line_empty += 1;
        } else {
          # case: % with optionally leading white spaces:
          if ($_ =~ /^\s*\%/ and not $fwdslash_star_detected) {
            $line_cmt_Mercury_style += 1;
          } else {
            if (not $fwdslash_star_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp11)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($hash_equal_detected) {
      $line_of_block_comment11 += 1;
    }

    # at the moment, only caring about:
    #   beginning #=: with potentially leading white spaces and any kind of stuff beyond #=..
    #   ending    =#: with potentially any kind of stuff before ..=# and potentially trailing white spaces
    if ($_ =~ /^\s*#=/ and not $hash_equal_detected) {
      $hash_equal_detected = 1;
      $equal_hash_detected = 0;
      print "  hash_equal_detected", "\n";
      $line_of_block_comment11 += 1;
    } else {
      if ($_ =~ /=#\s*$/ and $hash_equal_detected) {
        $hash_equal_detected = 0;
        $equal_hash_detected = 1;
        print "  equal_hash_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $hash_equal_detected) {
          $line_empty += 1;
        } else {
          # case: # with optionally leading white spaces:
          if ($_ =~ /^\s*#/ and not $hash_equal_detected) {
            $line_cmt_hash += 1;
          } else {
            if (not $hash_equal_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp12)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($hash_bracket_detected) {
      $line_of_block_comment12 += 1;
    }

    # at the moment, only caring about:
    #   beginning #[: with potentially leading white spaces and any kind of stuff beyond #=..
    #   ending    ]#: with potentially any kind of stuff before ..=# and potentially trailing white spaces
    if ($_ =~ /^\s*#\[/ and not $hash_bracket_detected) {
      $hash_bracket_detected = 1;
      $bracket_hash_detected = 0;
      print "  hash_bracket_detected", "\n";
      $line_of_block_comment12 += 1;
    } else {
      if ($_ =~ /\]#\s*$/ and $hash_bracket_detected) {
        $hash_bracket_detected = 0;
        $bracket_hash_detected = 1;
        print "  bracket_hash_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $hash_bracket_detected) {
          $line_empty += 1;
        } else {
          # case: # with optionally leading white spaces:
          if ($_ =~ /^\s*#/ and not $hash_bracket_detected) {
            $line_cmt_hash += 1;
          } else {
            if (not $hash_bracket_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp13)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($equal_begin_detected) {
      $line_of_block_comment13 += 1;
    }

    # at the moment, only caring about:
    #   beginning =begin: with potentially leading white spaces and any kind of stuff beyond #=..
    #   ending    : with potentially any kind of stuff before ..=# and potentially trailing white spaces
    if ($_ =~ /^\s*\=begin/ and not $equal_begin_detected) {
      $equal_begin_detected = 1;
      $equal_end_detected = 0;
      print "  equal_begin_detected", "\n";
      $line_of_block_comment13 += 1;
    } else {
      if ($_ =~ /\=end\s*$/ and $equal_begin_detected) {
        $equal_begin_detected = 0;
        $equal_end_detected = 1;
        print "  equal_end_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $equal_begin_detected) {
          $line_empty += 1;
        } else {
          # case: # with optionally leading white spaces:
          if ($_ =~ /^\s*#/ and not $equal_begin_detected) {
            $line_cmt_hash += 1;
          } else {
            if (not $equal_begin_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


# Smalltalk doesn't allow nested comments, like for example "..."..."..."
# here are no block comments allowed and no mix of source code and comments in the same line!!
if ( grep(/^$language_ext$/, @lang_grp14)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    # detect a comment line:
    if ($_ =~ /^\s*\"{1}.*\"{1}\s*$/) {
      $line_cmt_Smalltalk_style += 1;
    } else {
      # detect an empty line:
      if ($_ =~ /^\s*$/) {
        $line_empty += 1;
      } else {
        # now, we have only the possibility of a line of source code:
        $source_code_line_count += 1;
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp15)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($curly_minus_detected) {
      $line_of_block_comment15 += 1;
    }

    # at the moment, only caring about:
    #   beginning {-: with potentially leading white spaces and any kind of stuff beyond {-..
    #   ending    -}: with potentially any kind of stuff before ..-} and potentially trailing white spaces
    # For Haskell, {-# and #-} must be excluded! These are compiler directives (pragmas) to enable language extensions.
    if ($_ =~ /^\s*\{\-(?!#)/ and not $curly_minus_detected) {
      $curly_minus_detected = 1;
      $minus_curly_detected = 0;
      print "  curly_minus_detected", "\n";
      $line_of_block_comment15 += 1;
    } else {
      if ($_ =~ /(?!#)\-\}\s*$/ and $curly_minus_detected) {
        $curly_minus_detected = 0;
        $minus_curly_detected = 1;
        print "  minus_curly_detected", "\n";
      } else {
        # case: empty line or line with white spaces:
        if ($_ =~ /^\s*$/ and not $curly_minus_detected) {
          $line_empty += 1;
        } else {
          # case: -- with optionally leading white spaces:
          if ($_ =~ /^\s*\-\-/ and not $curly_minus_detected) {
            $line_cmt_minus_dbl += 1;
          } else {
            if (not $curly_minus_detected) {
              $source_code_line_count += 1;
            }
          }
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp16)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($_ =~ /^\s*\".*\"\s*$/) {
      print "  simple_doc_string_detected", "\n";
      $line_of_simple_doc_string += 1;
    } else {
      # case: empty line or line with white spaces:
      if ($_ =~ /^\s*$/) {
        $line_empty += 1;
      } else {
        # case: ; with optionally leading white spaces:
        if ($_ =~ /^\s*;/) {
          $line_cmt_Lisp_style += 1;
        } else {
          $source_code_line_count += 1;
        }
      }
    }
  }
}


if ( grep(/^$language_ext$/, @lang_grp17)) {
  while ( <FILE> ) {
    chomp( $_ );

    $line_count += 1;
    # print $_ , "\n";  # $_ is the current line

    if ($bracket_star_detected) {
      $line_of_block_comment4 += 1;
    }

    # (*..*): with potentially leading and trailing white spaces and any kind of stuff in between
    if ($_ =~ /^\s*\(\*.*\*\)\s*$/ and not $bracket_star_detected) {
      $line_cmt_ML_style += 1;
    } else {
      if ($_ =~ /^\s*\(\*\s*$/ and not $bracket_star_detected) {
        $bracket_star_detected = 1;
        $star_bracket_detected = 0;
        print "  bracket_star_detected", "\n";
        $line_of_block_comment4 += 1;
      } else {
        if ($_ =~ /^\s*\*\)\s*$/ and $bracket_star_detected) {
          $bracket_star_detected = 0;
          $star_bracket_detected = 1;
          print "  star_bracket_detected", "\n";
        } else {
          if ($_ =~ /^\s*\/\// and not $bracket_star_detected) {
            $line_cmt_fwdslash_dbl += 1;  # Delphi stype comment for the rest of line
          } else {
            # case: solo empty line or solo line with white spaces:
            if ($_ =~ /^\s*$/ and not $bracket_star_detected) {
              $line_empty += 1;
            } else {
              if (not $bracket_star_detected) {
                $source_code_line_count += 1;
              }
            }
          }
        }
      }
    }
  }
}


close( FILE );

print "\ntotal number of lines = ", $line_count;
print "\nnumber of lines of source code (estimated) = ", $source_code_line_count, "\n";

print "\nnumber of empty lines = ", $line_empty;
print "\nnumber of lines with ___// = ", $line_cmt_fwdslash_dbl;
print "\nnumber of lines with ___# = ", $line_cmt_hash;
print "\nnumber of lines with ___-- = ", $line_cmt_minus_dbl;
print "\nnumber of lines with ___(*..*)___ = ", $line_cmt_ML_style;
print "\nnumber of lines with ___;(;) = ", $line_cmt_Lisp_style;
print "\nnumber of lines with ___' = ", $line_cmt_Basic_style;
print "\nnumber of lines with ___% = ", $line_cmt_Mercury_style;
print "\nnumber of lines with ___! = ", $line_cmt_Fortran_style;
print "\nnumber of lines with ___>* = ", $line_cmt_COBOL_style;
print "\nnumber of lines with ___\" = ", $line_cmt_Smalltalk_style;
print "\nnumber of lines with ___\\ = ", $line_cmt_Forth_style;
print "\nnumber of lines with ___NB\. = ", $line_cmt_J_style;
print "\nnumber of lines with ___⍝ = ", $line_cmt_APL_style;
print "\nnumber of lines in block comment: \/\* ... \*\/ = ", $line_of_block_comment2;
print "\nnumber of lines in block comment: \"\"\" ... \"\"\" = ", $line_of_block_comment3;
print "\nnumber of lines in block comment: \(\* ... \*\) = ", $line_of_block_comment4;
print "\nnumber of lines in block comment: <# ... #> = ", $line_of_block_comment5;
print "\nnumber of lines in block comment: #| ... |# = ", $line_of_block_comment7;
print "\nnumber of lines in block comment: /' ... '/ = ", $line_of_block_comment8;
print "\nnumber of lines in block comment: --[[ ... ]] = ", $line_of_block_comment9;
print "\nnumber of lines in block comment: #= ... =# = ", $line_of_block_comment11;
print "\nnumber of lines in block comment: #[ ... ]# = ", $line_of_block_comment12;
print "\nnumber of lines in block comment: =begin ... =end = ", $line_of_block_comment13;
print "\nnumber of lines in block comment: {- ... -} = ", $line_of_block_comment15;
print "\nnumber of lines in simple document string: \" ... \" = ", $line_of_simple_doc_string;


print "\n";

# end of lines_of_source_code_count.pl
