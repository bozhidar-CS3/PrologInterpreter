module Main where
import Syntax
import Parser
import Engine

loadFile :: FilePath ->IO String 
loadFile path = readFile path