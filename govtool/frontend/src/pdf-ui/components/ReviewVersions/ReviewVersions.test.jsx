import { ThemeProvider } from '@mui/material';
import { render, screen, waitFor } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';

vi.mock('../../lib/api', () => ({ getProposals: vi.fn() }));

import { getProposals } from '../../lib/api';
import ReviewVersions from './index';

describe('ReviewVersions', () => {
    it("loads none of a version's images until asked", async () => {
        getProposals.mockResolvedValue({
            proposals: [
                {
                    id: 1,
                    attributes: {
                        createdAt: '2026-09-12T00:00:00.000Z',
                        content: {
                            attributes: {
                                prop_name: 'A proposal',
                                prop_rev_active: true,
                                createdAt: '2026-09-12T00:00:00.000Z',
                                prop_abstract:
                                    '![a](https://img.example/abstract.png)',
                                prop_motivation:
                                    '![m](https://img.example/motivation.png)',
                                prop_rationale:
                                    '![r](https://img.example/rationale.png)',
                            },
                        },
                    },
                },
            ],
        });
        render(
            <ThemeProvider theme={theme}>
                <ReviewVersions open onClose={() => {}} id='1' />
            </ThemeProvider>
        );

        await waitFor(() =>
            expect(
                screen.getAllByTestId('markdown-image-button')
            ).toHaveLength(3)
        );
        expect(
            document.querySelector('img[src^="https://img.example"]')
        ).toBeNull();
    });
});
