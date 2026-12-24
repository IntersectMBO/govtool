import { describe, expect, it } from 'vitest';

import {
    isConstitutionIncomplete,
    isScriptHash,
    isWebPage,
} from '../constitution';

const SCRIPT_HASH = 'fa24fb305126805cf2164c161d852a0e7330cf988f1fe558cf7d4a64';

describe('isScriptHash', () => {
    it.each([
        [SCRIPT_HASH, true],
        [SCRIPT_HASH.toUpperCase(), true],
        [` ${SCRIPT_HASH}\n`, true],
        [SCRIPT_HASH.slice(1), false],
        [`${SCRIPT_HASH}00000000`, false],
        ['z'.repeat(56), false],
        ['', false],
        [null, false],
        [undefined, false],
    ])('%j: %s', (value, expected) => {
        expect(isScriptHash(value)).toBe(expected);
    });
});

describe('isWebPage', () => {
    it.each([
        ['<!DOCTYPE html><html><body>1. Text</body></html>'],
        ['\ufeff\n  <!doctype html>'],
        ['<html lang="en">'],
        ['<!-- listing -->\n<HTML>'],
        ['<?xml version="1.0"?>\n<!DOCTYPE html PUBLIC "x">'],
    ])('is a page: %j', (data) => {
        expect(isWebPage(data)).toBe(true);
    });

    it.each([
        ['# Constitution\n\nServed as <html> by some sites'],
        ['<h1 align="center">Constitution</h1>\n\nWe, the community'],
        ['We, the community'],
        [''],
        [null],
        [{ body: '<html>' }],
    ])('is a document: %j', (data) => {
        expect(isWebPage(data)).toBe(false);
    });
});

describe('isConstitutionIncomplete', () => {
    const url = 'https://example.com/constitution.txt';
    const withScript = {
        prop_constitution_url: url,
        prop_have_guardrails_script: true,
        prop_guardrails_script_url: 'https://example.com/script',
        prop_guardrails_script_hash: SCRIPT_HASH,
    };

    it('needs only the URL without a new script', () => {
        expect(isConstitutionIncomplete({ prop_constitution_url: url })).toBe(
            false
        );
        expect(isConstitutionIncomplete({})).toBe(true);
        expect(isConstitutionIncomplete(undefined)).toBe(true);
    });

    it("needs a new script's URL and a real hash", () => {
        expect(isConstitutionIncomplete(withScript)).toBe(false);
        expect(
            isConstitutionIncomplete({
                ...withScript,
                prop_guardrails_script_url: '',
            })
        ).toBe(true);
        expect(
            isConstitutionIncomplete({
                ...withScript,
                prop_guardrails_script_hash: 'zz',
            })
        ).toBe(true);
    });

    it('follows the errors of the URL fields', () => {
        expect(
            isConstitutionIncomplete(withScript, {
                prop_constitution_url: 'Invalid URL format',
            })
        ).toBe(true);
        expect(
            isConstitutionIncomplete(withScript, {
                prop_guardrails_script_url: 'Invalid URL format',
            })
        ).toBe(true);
        // An error left by a script that is no longer offered.
        expect(
            isConstitutionIncomplete(
                { prop_constitution_url: url },
                { prop_guardrails_script_url: 'Url is mandatory' }
            )
        ).toBe(false);
    });
});
