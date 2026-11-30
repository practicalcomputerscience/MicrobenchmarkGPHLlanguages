{-
random_bitstring_and_flexible_password_generator.purs

2026-11-30

build on Ubuntu 24 LTS: do this only once:
                        $ mkdir random_bitstring_and_flexible_password_generator
                        $ cd random_bitstring_and_flexible_password_generator
                        $ spago init
                        $ spago test
                        # this is for bundling the PureScript app into one JavaScript file at ./random_bitstring_and_flexible_password_generator/index.js:
                        $ npm install --save-dev esbuild
                        $ npm approve-scripts esbuild
                        $ spago install random lists strings exceptions node-fs  -- install if not done yet
                        $ npm install readline-sync

                        add: "type": "module",  to top of config file ./random_bitstring_and_flexible_password_generator/package.json to
                             pars this file as a ES module and thus avoid any performance overhead by
                             not testing it for CommonJS.

                        do this with every source code change:
                        edit Main.purs (this file) in subdir ./random_bitstring_and_flexible_password_generator/src/Main.purs
                        $ PATH="$PWD/node_modules/.bin:$PATH" spago bundle --platform node  # expand PATH to the esbuild executable

run on Ubuntu 24 LTS:   $ node ./index.js


Have also this JavaScript file named Main.js in the same ./src directory:
import readlineSync from "readline-sync";
export const askLine = prompt => () =>
  readlineSync.question(prompt);


$ purs --version
0.15.16
$ spago --version
1.0.5
$ node --version
v24.13.0
$

-}


module Main where


import Prelude

import Effect (Effect)
import Effect.Console (log)  -- log is an effectful function
import Effect.Exception (catchException)

import Effect.Random (randomInt)
-- see for example at: https://github.com/purescript/purescript-lcg/blob/master/src/Random/LCG.purs

import Data.Array as Array  -- Helper functions for working with immutable Javascript arrays.
                            -- https://pursuit.purescript.org/packages/purescript-arrays/7.3.1/docs/Data.Array

import Data.List as List  -- https://github.com/purescript/purescript-lists
                          -- This module is an improvement over Data.Array when working with immutable lists of data
                          -- in a purely-functional setting, but does not have good random-access performance.

import Data.Int (toStringAs, binary, hexadecimal, fromString, fromStringAs)
-- https://github.com/purescript/purescript-strings/blob/master/src/Data/String/CodePoints.purs

import Data.String as String
import Data.String.CodeUnits as CodeUnits

import Node.Encoding (Encoding(..))
import Node.FS.Sync (writeTextFile)  -- Google AI

import Data.Maybe (fromMaybe, isJust)  -- Maybe data type is for optional values

import Data.Char (fromCharCode)

import Data.String.Regex (regex, test)
import Data.String.Regex.Flags (noFlags)

import Data.Either (Either(..))

foreign import askLine :: String -> Effect String
-- from npm's readlineSync.question(): https://www.npmjs.com/package/readline-sync


-- Constants
end :: Int  -- explicit type declaration; this can only be done individually
            -- name END is not working: always use small (initial) letters for names of own variables
end = 62500  -- 62500 for exactly 1M binary digits
-- end = 25  -- for testing

m :: Int
m      = 65521  -- = 2^16 - 15
a :: Int
a      = 17364
c :: Int
c      = 0

n_char_default :: Int
n_char_default = 12

file_bits_x :: String
file_bits_x   = "random_bitstring.bin"
file_bits_hex :: String
file_bits_hex = "random_bitstring.byte"

print_re :: String
print_re = "^[!-~]$"
alnum_re :: String
alnum_re = "^[A-Za-z0-9]$"


-----------------------------------------------------------------------------
-- user defined functions

-- Google AI (~Mercury names):
pad_left :: String -> Int -> String
pad_left s width =
  let
    pad_count = width - String.length s
  in
    if pad_count <= 0 then s
    else CodeUnits.fromCharArray (Array.replicate pad_count '0') <> s


-- mostly done with Duck.ai:
input_a_valid_number :: Int -> Effect Int
input_a_valid_number n_char = do
  answer_str <- askLine ("\nPassword of " <> show n_char <> " printable chars OK? 'y' or another integer number >= 8: ")

  let n_char_ = fromString answer_str  -- n_char is of the optional data type

  if answer_str == "y" then
    pure n_char
  else
    if isJust n_char_ && fromMaybe 0 n_char_ >= 8 then  -- fromMaybe 0 n_char_ extracts the number, using 0 if parsing fails
      pure (fromMaybe 0 n_char_)
    else do
      log "enter an integer number >= 8 or 'y'"
      input_a_valid_number n_char

  -- this would be a slightly shorter, but more elegant solution: 8 SLOC vs 9 SLOC:
  -- if answer_str == "y" then
  --   pure n_char
  -- else
  --   case fromString answer_str of
  --     Just n | n >= 8 -> pure n  -- '|' is the piping operator
  --     _ -> do
  --       log "enter an integer number >= 8 or 'y'"
  --       input_a_valid_number n_char


answer_yes_or_no :: Effect Boolean
answer_yes_or_no = do
  answer_str <- askLine ("\nDo you want me to use special characters like .;,+*... ? 'y' or 'n': ")
  pure (answer_str == "y")


-- end of user defined functions
-----------------------------------------------------------------------------


main :: Effect Unit
main = do  -- do to allow multiple effectful statements inside the function body

  x0 <- randomInt 1 (m - 1)  -- both edges are inclusive; randomInt is an effectful function: use <- for actions in a monad
  -- https://pursuit.purescript.org/packages/purescript-random/6.0.1/docs/Effect.Random#v:randomInt
  -- log ("x0 = " <> show x0)  -- for testing

  log "\ngenerating a random bit stream..."

  let
    masterloop :: Int -> Int -> List.List Int -> List.List String -> List.List String
                  -> { x_ :: Array Int, bits_x_ :: Array String, bits_hex_ :: Array String }
                  -- return a record; it's an inbuilt type
    masterloop n seed acc_nbr_list acc_bits_x_list acc_bits_hex_list =  -- no do here, only =, because this function is pure!
      if n < 1 then
        -- build the return record:
        { x_:         List.toUnfoldable (List.reverse acc_nbr_list)
        , bits_x_:    List.toUnfoldable (List.reverse acc_bits_x_list)
        , bits_hex_:  List.toUnfoldable (List.reverse acc_bits_hex_list)
        }
      else
        let
          new_seed = (a * seed + c) `mod` m
          bits_x_str   = pad_left (toStringAs binary new_seed) 16
          bits_hex_str = pad_left (toStringAs hexadecimal new_seed) 4
        in masterloop
             (n - 1) new_seed
             (List.Cons new_seed acc_nbr_list)
             (List.Cons bits_x_str acc_bits_x_list)
             (List.Cons bits_hex_str acc_bits_hex_list)


  let result_rec = masterloop end x0 List.Nil List.Nil List.Nil
  -- log ("x_ = " <> show result_rec.x_)  -- for testing
  -- log ("bits_x_ = " <> show result_rec.bits_x_)  -- for testing
  -- log ("bits_hex_ = " <> show result_rec.bits_hex_ <> "\n\n")   -- for testing

  let bits_x   = String.joinWith "" result_rec.bits_x_
  let bits_hex = String.joinWith "" result_rec.bits_hex_
  -- log ("bits_x = " <> show bits_x)  -- for testing
  -- log ("bits_hex = " <> show bits_hex)   -- for testing


  -- write bit stream to disk
  catchException
    (\err -> log $ "could not write to file: " <> file_bits_x <> " ! -- " <> show err)
      -- \<parameter list> starts an inlined lambda (anonymous function)
      -- <f1> $ <f2> is for chaining function calls: the result of <f2> is applied to <f1>
      -- => reducing parentheses in nested expressions to make code cleaner like this example:
      --    log $ show $ 1 + 2  ==  log (show (1 + 2))
    (do
      writeTextFile UTF8 file_bits_x bits_x
      log $ "Bit stream has been written to disk under name:  " <> file_bits_x)

  -- write byte stream to disk
  catchException
    (\err -> log $ "could not write to file: " <> file_bits_x <> " ! -- " <> show err)
    (do
      writeTextFile UTF8 file_bits_hex bits_hex
      log $ "Byte stream has been written to disk under name: " <> file_bits_hex)


  -- make a password of n_char printable chars: user input requested here
  n_char <- input_a_valid_number n_char_default  -- input_a_valid_number is an effectful function
  -- log ("n_char = " <> show n_char)  -- for testing

  with_special_chars <- answer_yes_or_no
  -- log ("with_special_chars = " <> show with_special_chars)  -- for testing

  let pattern = if with_special_chars then print_re else alnum_re
  -- log ("pattern = " <> show pattern)  -- for testing


  let x = result_rec.x_  -- x is of type array already

  let  -- with support from Duck.ai:
    pw_generator :: Array Int -> Int -> Int -> String -> String  -- return a string
    pw_generator x_arr n j pw_str =  -- n: number of pw chars; j: counter for x_arr
      if String.length pw_str >= n then
        pw_str
      else
        let
          bin0_ = fromMaybe 0 (Array.index x_arr j)
          -- Array.index x_arr j is of the optional data type (Maybe Int)! (array access could fail!)
          bin0 = pad_left (toStringAs binary bin0_) 16
          -- log ("bin0 = " <> show bin0)  -- for testing => THIS IS NOT WORKING HERE, BECAUSE pw_generator IS A PURE FUNCTION!

          bin0_0 = String.take 8 bin0
          bin0_1 = String.take 8 (String.drop 8 bin0)

          char0 = fromMaybe 0 (fromStringAs binary bin0_0)
          char1 = fromMaybe 0 (fromStringAs binary bin0_1)

          char0a = fromMaybe "" (CodeUnits.singleton <$> fromCharCode char0)
          char1a = fromMaybe "" (CodeUnits.singleton <$> fromCharCode char1)

          char0_add =
            case regex pattern noFlags of
              Left _        -> ""
              Right compiled_regex -> if test compiled_regex char0a then char0a else ""

          char1_add =
            if String.length pw_str < n then
              case regex pattern noFlags of
                Left _        -> ""
                Right compiled_regex -> if test compiled_regex char1a then char1a else ""
            else ""

          new_pw_str = pw_str <> char0_add <> char1_add

        in pw_generator x_arr n (j + 1) new_pw_str


  let pw_chars = pw_generator x n_char 0 ""

  log ("\nYour password of " <> show n_char <> " characters is: " <> pw_chars)

-- end of random_bitstring_and_flexible_password_generator.purs
