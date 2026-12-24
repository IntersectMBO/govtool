import { ThemeProvider } from '@mui/material/styles';
import { render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { MemoryRouter } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';
import InformationStorageStep from './InformationStorageStep';

const buildConstitution = vi.hoisted(() => vi.fn());
const submitTx = vi.hoisted(() => vi.fn());
const getViaProxy = vi.hoisted(() => vi.fn());
const addErrorAlert = vi.hoisted(() => vi.fn());
const getEnactedProposalDetails = vi.hoisted(() => vi.fn());
const METADATA_HASH = vi.hoisted(() => 'ab'.repeat(32));
// One context value: the step makes its file again when the wallet changes.
const ctx = vi.hoisted(() => ({
    validateMetadata: async () => ({ valid: true }),
    addErrorAlert,
    getEnactedProposalDetails,
    walletAPI: {
        buildNewConstitutionGovernanceAction: buildConstitution,
        buildSignSubmitConwayCertTx: submitTx,
        createGovernanceActionJsonLD: async () => ({}),
        createHash: async () => METADATA_HASH,
    },
}));

vi.mock('../../../context/context', () => ({ useAppContext: () => ctx }));
vi.mock('../../../lib/api', async (importOriginal) => ({
    ...(await importOriginal()),
    getViaProxy,
    updateProposalContent: async () => ({}),
}));

const DOCUMENT_URL = 'https://example.com/constitution.txt';
const BODY_HASH = 'cd'.repeat(32);
const SCRIPT_HASH = 'ef'.repeat(28);
const SCRIPT_IN_FORCE = 'fa'.repeat(28);
const enacted = (description) => ({
    hash: '77'.repeat(32),
    index: 0,
    description,
});
// What axios throws for an answer that is not 2xx.
const failure = (status, data) =>
    Object.assign(new Error(`${status}`), { response: { status, data } });

const submit = async (constitution = {}) => {
    const user = userEvent.setup();
    const proposal = {
        id: 12,
        attributes: {
            content: {
                id: 99,
                attributes: {
                    gov_action_type_id: 3,
                    proposal_constitution_content: {
                        data: {
                            attributes: {
                                prop_constitution_url: DOCUMENT_URL,
                                prop_have_guardrails_script: false,
                                prop_guardrails_script_url: null,
                                prop_guardrails_script_hash: null,
                                ...constitution,
                            },
                        },
                    },
                },
            },
        },
    };
    render(
        <ThemeProvider theme={theme}>
            <MemoryRouter>
                <InformationStorageStep
                    proposal={proposal}
                    handleCloseSubmissionDialog={() => {}}
                />
            </MemoryRouter>
        </ThemeProvider>
    );
    await user.type(
        screen.getByTestId('url-input'),
        'https://example.com/a.jsonld'
    );
    await user.click(screen.getByTestId('submit-button'));
};

const expectRefused = async (message) => {
    await waitFor(() =>
        expect(addErrorAlert).toHaveBeenCalledWith(
            expect.stringContaining(message),
            10000
        )
    );
    expect(addErrorAlert).toHaveBeenCalledTimes(1);
    expect(buildConstitution).not.toHaveBeenCalled();
    expect(submitTx).not.toHaveBeenCalled();
};

describe('submitting an Updates to the Constitution proposal', () => {
    beforeEach(() => {
        vi.clearAllMocks();
        vi.spyOn(console, 'error').mockImplementation(() => {});
        vi.spyOn(window, 'alert').mockImplementation(() => {});
        buildConstitution.mockResolvedValue({});
        submitTx.mockResolvedValue('tx');
        getViaProxy.mockResolvedValue({
            status: 200,
            data: 'x',
            bodyHash: BODY_HASH,
        });
        getEnactedProposalDetails.mockResolvedValue(
            enacted({ guardrailsScriptHash: SCRIPT_IN_FORCE })
        );
    });

    it.each([
        ['text', 'We, the "Cardano" community\r\n'],
        ['JSON', { a: 1 }],
    ])(
        "puts the hash of the document's own bytes on chain: %s",
        async (_, data) => {
            getViaProxy.mockResolvedValue({
                status: 200,
                data,
                bodyHash: BODY_HASH,
            });
            await submit();
            await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
            expect(getViaProxy).toHaveBeenCalledWith('', {
                url: DOCUMENT_URL,
                method: 'GET',
            });
            expect(buildConstitution.mock.calls[0][0]).toMatchObject({
                url: 'https://example.com/a.jsonld',
                hash: METADATA_HASH,
                constitutionUrl: DOCUMENT_URL,
                constitutionHash: BODY_HASH,
            });
            expect(addErrorAlert).not.toHaveBeenCalled();
        }
    );

    it('puts the URL it read on chain, without the spaces around it', async () => {
        await submit({ prop_constitution_url: ` ${DOCUMENT_URL}\n` });
        await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
        expect(getViaProxy.mock.calls[0][1].url).toBe(DOCUMENT_URL);
        expect(buildConstitution.mock.calls[0][0].constitutionUrl).toBe(
            DOCUMENT_URL
        );
    });

    it.each([
        ['is missing', null],
        ['is not a URL', 'constitution.txt'],
        ['is over 128 bytes', `${DOCUMENT_URL}?${'a'.repeat(100)}`],
    ])('reads and builds nothing when its URL %s', async (_, url) => {
        await submit({ prop_constitution_url: url });
        await expectRefused('constitution URL is not valid');
        expect(getViaProxy).not.toHaveBeenCalled();
    });

    it('builds nothing for a web page that shows the document', async () => {
        getViaProxy.mockResolvedValue({
            status: 200,
            data: '\n<!DOCTYPE html><html><body>We, the community</body></html>',
            bodyHash: BODY_HASH,
        });
        await submit();
        await expectRefused('opens a web page');
    });

    // What the proposer can put right, in the document or its URL.
    it.each([
        ['an empty document', { status: 200, data: null, bodyHash: null }],
        ['part of a document', { status: 206, data: 'x', bodyHash: BODY_HASH }],
    ])('builds nothing for %s', async (_, response) => {
        getViaProxy.mockResolvedValue(response);
        await submit();
        await expectRefused('Check that its URL is public');
    });
    it.each([
        ['not found', 404, 'Request failed with status code 404'],
        ['private', 401, 'Request failed with status code 401'],
        ['at a blocked address', 400, 'Destination not allowed'],
        ['unreachable or too large', 502, 'Upstream request failed'],
    ])('builds nothing for a document that is %s', async (_, status, error) => {
        getViaProxy.mockRejectedValue(failure(status, { error, details: null }));
        await submit();
        await expectRefused('Check that its URL is public');
    });

    // What is not the proposer's to put right.
    it.each([
        ['no hash', { status: 200, data: 'x' }],
        ['a hash cut short', { status: 200, data: 'x', bodyHash: 'cd' }],
    ])(
        'does not blame the URL when the forum backend sends %s',
        async (_, response) => {
            getViaProxy.mockResolvedValue(response);
            await submit();
            await expectRefused('could not check the new constitution');
        }
    );
    it.each([
        ['the forum session ended', failure(401, { error: { status: 401 } })],
        ['the forum backend is down', failure(502, '<html>Bad Gateway')],
        [
            'the gateway is busy',
            failure(429, { error: 'Request failed with status code 429' }),
        ],
        [
            'the host is failing',
            failure(503, { error: 'Request failed with status code 503' }),
        ],
        ['the network fails', new Error('Network Error')],
    ])('does not blame the URL when %s', async (_, error) => {
        getViaProxy.mockRejectedValue(error);
        await submit();
        await expectRefused('could not check the new constitution');
    });

    describe('guardrails script', () => {
        it.each([
            ['', SCRIPT_HASH],
            [', in upper case', SCRIPT_HASH.toUpperCase()],
        ])("names the proposal's new script%s", async (_, hash) => {
            await submit({
                prop_have_guardrails_script: true,
                prop_guardrails_script_hash: ` ${hash}\n`,
            });
            await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
            expect(buildConstitution.mock.calls[0][0].scriptHash).toBe(hash);
        });

        it('keeps the script in force when the proposal has none', async () => {
            await submit();
            await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
            expect(buildConstitution.mock.calls[0][0].scriptHash).toBe(
                SCRIPT_IN_FORCE
            );
        });

        // Two reads could name one constitution's script and another's action.
        it('takes the script and the previous action from one read', async () => {
            await submit();
            await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
            expect(getEnactedProposalDetails.mock.calls).toEqual([
                ['NewConstitution'],
            ]);
            expect(buildConstitution.mock.calls[0][0]).toMatchObject({
                prevGovernanceActionHash: '77'.repeat(32),
                prevGovernanceActionIndex: '0',
            });
        });

        it.each([
            [
                'the constitution in force has none',
                enacted({ guardrailsScriptHash: null }),
            ],
            ['no constitution was enacted', null],
        ])('names none when %s', async (_, details) => {
            getEnactedProposalDetails.mockResolvedValue(details);
            await submit();
            await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
            const built = buildConstitution.mock.calls[0][0];
            expect(built.scriptHash).toBeUndefined();
            expect(built.prevGovernanceActionHash).toBe(details?.hash);
        });

        it.each([
            ['names no script', async () => enacted(null)],
            ['fails', () => Promise.reject(new Error('503'))],
        ])(
            'builds nothing when the read of the one in force %s',
            async (_, read) => {
                getEnactedProposalDetails.mockImplementation(read);
                await submit();
                await expectRefused('the constitution now in force');
            }
        );

        it('builds nothing when nothing can read the one in force', async () => {
            ctx.getEnactedProposalDetails = undefined;
            try {
                await submit();
                await expectRefused('the constitution now in force');
            } finally {
                ctx.getEnactedProposalDetails = getEnactedProposalDetails;
            }
        });

        it.each([
            ['is missing', null],
            ['is not a script hash', 'zz'],
            ['is as long as a document hash', BODY_HASH],
        ])('builds nothing when its hash %s', async (_, hash) => {
            await submit({
                prop_have_guardrails_script: true,
                prop_guardrails_script_hash: hash,
            });
            await expectRefused('guardrails script hash');
        });
    });
});
