'use strict';
// How a phone number is written in this service's log: its last three digits,
// enough to follow one sign-in from line to line and no more. docs/logs.md.

/** « …678 » for a number, with or without its country. */
const mask = (number) => `…${String(number ?? '').slice(-3)}`;

/** Somebody else's text (a gateway's answer), with every long number shortened. */
const maskNumbers = (text) => String(text ?? '').replace(/\+?\d(?:[ .-]?\d){7,}/g, (n) => mask(n.replace(/\D/g, '')));

module.exports = { mask, maskNumbers };
