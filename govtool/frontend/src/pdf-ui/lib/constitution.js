// The checks a constitution proposal gets in its forms and before it goes on
// chain, where a wrong hash can not be put right.

/** A guardrails script's hash: blake2b-224, 56 hexadecimal characters. */
export const isScriptHash = (value) =>
    /^[0-9a-f]{56}$/i.test(value?.trim() ?? '');

/**
 * Whether a document the forum backend read is a web page: one that shows the
 * document, or a gateway's list of an IPFS folder. Its bytes are the page's,
 * not the document's, and often differ between loads or gateways.
 */
export const isWebPage = (data) => {
    if (typeof data !== 'string') return false;
    const start = data.trimStart().slice(0, 1024);
    return start.startsWith('<') && /<(!doctype\s+html|html)[\s>]/i.test(start);
};

/** Whether the form still lacks something, or holds a value it refuses. */
export const isConstitutionIncomplete = (constitution, errors = {}) =>
    !constitution?.prop_constitution_url ||
    Boolean(errors.prop_constitution_url) ||
    (Boolean(constitution.prop_have_guardrails_script) &&
        (!constitution.prop_guardrails_script_url ||
            Boolean(errors.prop_guardrails_script_url) ||
            !isScriptHash(constitution.prop_guardrails_script_hash)));
