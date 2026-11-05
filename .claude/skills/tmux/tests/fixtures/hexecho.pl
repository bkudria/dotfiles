#!/usr/bin/perl
# Prints every byte it reads as two hex digits, with the terminal in raw mode so nothing is translated
# or echoed. Prints "ready" once raw mode is on, and "bye" when it reads q, then exits.
use strict;
use warnings;

system 'stty', 'raw', '-echo';
$| = 1;
print "ready\r\n";
while (sysread STDIN, my $byte, 1) {
  last if $byte eq 'q';
  printf '%02x ', ord $byte;
}
system 'stty', 'sane';
print "\r\nbye\r\n";
