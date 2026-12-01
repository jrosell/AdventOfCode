## AdventOfCode

[Advent of Code](https://adventofcode.com/) is an Advent calendar of small programming puzzles for a variety of skill sets and skill levels that can be solved in any programming language you like.

I don't expect to be able to complete each solution every day, but I will try to save all my solutions here.

I don't have any rules I follow, but I I will end up doing most solutions using R and tidyverse for the fun of doing it.

You can check them [here](https://jrosell.github.io/AdventOfCode/).


### To use the adventofcode_input function...

You have to set ADVENT_SESSION in your .Renviron to your Advent of Code cookie. Example of how to get that in Chrome:

* Visit [adventofcode.com](https://adventofcode.com/), and log in
* Right click + Inspect to view Developer Tools
* Select the Network tab
* Refresh the page, and select the "adventofcode.com" request
* Under Request Headers, there should be a cookie including `session=<cookie here>`. Copy that without the session=.