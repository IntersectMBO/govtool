'use client';

import React, { useState, useEffect, useRef } from 'react';

import { Box } from '@mui/material';
import { Button, Spacer, Typography } from '@atoms';
import { MetadataFailureDetails, Step } from '@molecules';
import { PdfInput } from '../../PdfFields';
import { useNavigate } from 'react-router';
import { useAppContext } from '../../../context/context';
import {
    CheckingDataModal,
    ExternalDataNotMatchModal,
    MetadataErrorModal,
    hasMetadataErrorModal,
    UrlErrorModal,
    CancelRegistrationModal,
    GovernanceActionSubmittedModal,
    InsufficientBallanceModal,
} from '../../../components/SubmissionGovernanceAction';
import { getViaProxy } from '../../../lib/api';
import {
    beginSubmission,
    endSubmission,
    recordSubmission,
    unrecordedMessage,
} from '../../../lib/submission';
import {
    getHardForkContent,
    isBlankValue,
    isValidURLFormat,
    isValidURLLength,
    openInNewTab,
} from '../../../lib/utils';
import { ICONS } from '@/consts/icons';
// The create form's conversion, so both refuse the same amounts.
import { adaToLovelace } from '@/utils/adaAmount';
import { readSubmissionError } from '@/utils/submissionError';
import { PDF_PATHS } from '@consts';
import {
    StepBox,
    StepButtons,
    StepHeading,
    stepButtonSx,
} from '../../CreationGoveranceAction/StepLayout';

const InformationStorageStep = ({
    proposal,
    handleCloseSubmissionDialog,
    handleGoToDataEdit = handleCloseSubmissionDialog,
}) => {
    const navigate = useNavigate();
    const {
        walletAPI,
        validateMetadata,
        getEnactedProposalDetails,
        addErrorAlert,
    } = useAppContext();
    const [jsonLdData, setJsonLdData] = useState({});
    const [hashData, setHashData] = useState('');
    const [fileURL, setFileURL] = useState('');

    const [showCheckingDataModal, setCheckingDataModal] = useState(false);
    const [showExternalDataNotMatchModal, setShowExternalDataNotMatchModal] =
        useState(false);
    const [showUrlErrorModal, setShowUrlErrorModal] = useState(false);
    // What the failed check knows (its fetch report, or why it could not
    // run), shown in whichever error modal opens (D152).
    const [metadataFailure, setMetadataFailure] = useState(null);
    // The status shown by MetadataErrorModal, or null while it is closed.
    const [metadataErrorStatus, setMetadataErrorStatus] = useState(null);
    const [showCancelRegistrationModal, setShowCancelRegistrationModal] =
        useState(false);
    const [
        showGovernanceActionSubmittedModal,
        setShowGovernanceActionSubmittedModal,
    ] = useState(false);
    // The transaction the forum could not be told about.
    const [unrecordedTxHash, setUnrecordedTxHash] = useState(null);
    // The user can leave while the wallet waits, and then sign.
    const isOpen = useRef(true);
    useEffect(() => {
        isOpen.current = true;
        return () => {
            isOpen.current = false;
        };
    }, []);

    const [showInsufficientBallanceModal, setShowInsufficientBallanceModal] =
        useState(false);

    const [urlError, setUrlError] = useState('');

    const handleURLChange = (url) => {
        setFileURL(url);

        if (!url?.length) {
            return setUrlError('');
        }

        let errorMessage = '';

        if (!isValidURLFormat(url)) {
            errorMessage = 'Invalid URL';
        } else {
            const lengthValidation = isValidURLLength(url);
            if (lengthValidation !== true) {
                errorMessage = lengthValidation;
            }
        }

        setUrlError(errorMessage);
    };
    const openGuideAboutStoringInformation = () =>
        openInNewTab(
            'https://docs.gov.tools/using-govtool/govtool-functions/storing-information-offline'
        );

    const handleCreateGAJsonLD = async () => {
        // The forum discussion goes first, so voters can see the action was
        // discussed off chain; GovTool lists an action's references in order.
        const discussionUri = `${window.location.origin}${PDF_PATHS.proposalDiscussion}/${proposal?.id}`;
        const referencesList = [
            { label: 'Proposal discussion', uri: discussionUri },
        ];

        if (
            proposal?.attributes?.content?.attributes?.proposal_links?.length >
            0
        ) {
            proposal?.attributes?.content?.attributes?.proposal_links?.map(
                (reference) => {
                    if (reference?.prop_link === discussionUri) return;
                    referencesList.push({
                        label: reference?.prop_link_text || 'Label',
                        uri: reference?.prop_link,
                    });
                }
            );
        }

        const jsonLd = await walletAPI.createGovernanceActionJsonLD({
            title: proposal?.attributes?.content?.attributes?.prop_name,
            abstract: proposal?.attributes?.content?.attributes?.prop_abstract,
            motivation:
                proposal?.attributes?.content?.attributes?.prop_motivation,
            rationale:
                proposal?.attributes?.content?.attributes?.prop_rationale,
            references: referencesList,
        });

        if (!jsonLd) return;
        setJsonLdData(jsonLd);
        const hash = await walletAPI.createHash(jsonLd);
        setHashData(hash);
    };
    const proposalGATypeId =
        proposal?.attributes?.content?.attributes.gov_action_type_id;
    // For 10 s: the default 2 is too short to read two sentences.
    const failWith = (message, error) => {
        addErrorAlert(message, 10000);
        throw error;
    };
    // The previous action a new action of `type`'s lineage must name: the
    // last enacted one, or none when nothing of the lineage was enacted.
    const getPrevGovernanceAction = async (type) => {
        const enacted = getEnactedProposalDetails
            ? await getEnactedProposalDetails(type).catch((error) =>
                  failWith(
                      'GovTool could not read the last enacted action, which this one has to name. Try again in a moment.',
                      error
                  )
              )
            : null;
        return enacted
            ? {
                  prevGovernanceActionHash: enacted.hash,
                  prevGovernanceActionIndex: String(enacted.index),
              }
            : {};
    };
    const handleGASubmission = async () => {
        try {
            let url = fileURL;
            setCheckingDataModal(true);
            if (fileURL.startsWith('ipfs://')) {
                url = `https://ipfs.io/ipfs/${fileURL.replace('ipfs://', '')}`;
            }
            // A request that fails outright is GovTool's error, not the data's.
            const response = await validateMetadata({
                url: url,
                hash: hashData,
                standard: 'CIP108',
                verifyUrl: true,
            }).catch((error) => {
                console.error(error);
                return {
                    valid: false,
                    status: 'INTERNAL_ERROR',
                    error: String(error?.message ?? error),
                };
            });

            if (response?.valid) {
                let govActionBuilder = null;
                if (parseInt(proposalGATypeId) === 1) {
                    govActionBuilder =
                        await walletAPI.buildNewInfoGovernanceAction({
                            hash: hashData,
                            url: fileURL,
                        });
                    console.log(
                        '🚀 ~ handleGASubmission ~ walletAPI:',
                        walletAPI
                    );
                } else if (parseInt(proposalGATypeId) === 2) {
                    try {
                        govActionBuilder =
                            await walletAPI.buildTreasuryGovernanceAction({
                                hash: hashData,
                                url: fileURL,
                                withdrawals: getWithdrawalsArray(),
                            });
                    } catch (error) {
                        failWith(
                            `The governance action could not be prepared. ${readSubmissionError(error).text}`,
                            error
                        );
                    }
                    console.log(
                        '🚀 ~ handleGASubmission ~ govActionBuilder:',
                        govActionBuilder
                    );
                } else if (parseInt(proposalGATypeId) === 3) {
                    const constitUrl =
                        proposal?.attributes?.content?.attributes
                            .proposal_constitution_content.data.attributes
                            .prop_constitution_url;
                    const constiUrlHash = await getHashFromUrl(constitUrl);
                    govActionBuilder =
                        await walletAPI.buildNewConstitutionGovernanceAction({
                            hash: hashData,
                            url: fileURL,
                            constitutionUrl: constitUrl,
                            constitutionHash: constiUrlHash,
                            ...(await getPrevGovernanceAction(
                                'NewConstitution'
                            )),
                        });
                } else if (parseInt(proposalGATypeId) === 4) {
                    ///Motion of No Confidence
                    govActionBuilder =
                        await walletAPI.buildNoConfidenceGovernanceAction({
                            hash: hashData,
                            url: fileURL,
                            ...(await getPrevGovernanceAction('NoConfidence')),
                        });
                } else if (parseInt(proposalGATypeId) === 6) {
                    ///Hard Fork Initiation
                    const { major, minor } = getHardForkContent(
                        proposal?.attributes?.content?.attributes
                            ?.proposal_hard_fork_content
                    );
                    if (isBlankValue(major) || isBlankValue(minor)) {
                        throw new Error('The hard fork version is missing');
                    }
                    govActionBuilder =
                        await walletAPI.buildHardForkGovernanceAction({
                            major,
                            minor,
                            hash: hashData,
                            url: fileURL,
                            // The ledger wants the latest enacted hard fork
                            // now, not the one when the draft was saved.
                            ...(await getPrevGovernanceAction(
                                'HardForkInitiation'
                            )),
                        });
                }

                if (govActionBuilder) {
                    const tx = await walletAPI.buildSignSubmitConwayCertTx({
                        govActionBuilder: govActionBuilder,
                        type: 'createGovAction',
                    });

                    if (tx) {
                        const isRecorded = await recordSubmission(
                            proposal,
                            tx,
                            walletAPI
                        );
                        if (!isRecorded && !isOpen.current) {
                            addErrorAlert(unrecordedMessage(tx), 10000);
                        }
                        setUnrecordedTxHash(isRecorded ? null : tx);
                        setShowGovernanceActionSubmittedModal(true);
                    }
                }
            } else {
                console.error(response);
                setMetadataFailure({
                    anchor: { url, hash: hashData },
                    reportId: response?.reportId,
                    error: response?.error,
                });
                if (response?.status === 'URL_NOT_FOUND') {
                    setShowUrlErrorModal(true);
                } else if (hasMetadataErrorModal(response?.status)) {
                    setMetadataErrorStatus(response.status);
                } else {
                    setShowExternalDataNotMatchModal(true);
                }
            }
        } catch (error) {
            console.error(error);
            if (String(error?.message ?? error).includes('Insufficient')) {
                setShowInsufficientBallanceModal(true);
            }
        } finally {
            setCheckingDataModal(false);
        }
    };

    const submitOnce = async () => {
        setCheckingDataModal(true);
        const refusal = await beginSubmission(proposal);
        if (refusal) {
            setCheckingDataModal(false);
            return addErrorAlert(refusal, 10000);
        }
        try {
            await handleGASubmission();
        } finally {
            endSubmission(proposal);
        }
    };

    const getWithdrawalsArray = () => {
        let withdrawalsArray = [];
        let x =
            proposal?.attributes?.content?.attributes?.proposal_withdrawals.forEach(
                (withdrawal) => {
                    withdrawalsArray.push({
                        receivingAddress: withdrawal.prop_receiving_address,
                        amount: adaToLovelace(withdrawal.prop_amount),
                    });
                }
            );
        return withdrawalsArray;
    };

    const handleDownloadJsonLD = () => {
        const blob = new Blob([JSON.stringify(jsonLdData, null, 2)], {
            type: 'application/ld+json',
        });
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        a.download = 'data.jsonld';
        document.body.appendChild(a);
        a.click();
        document.body.removeChild(a);
        URL.revokeObjectURL(url);
    };

    async function getHashFromUrl(url) {
        try {
            if (!url) {
                throw new Error('url is not defined or null');
            }
            const response = await getViaProxy('', { url: url, method: 'GET' });
            if (response.status !== 200) {
                throw new Error(`HTTP error! Status: ${response.status}`);
            }
            const content =
                typeof response.data === 'string'
                    ? response.data
                    : JSON.stringify(response.data);
            const urlHash = await walletAPI.createHash(content);
            return urlHash;
        } catch (error) {
            alert(
                `Error fetching data from URL: Please verify that the URL is publicly accessible and try again.`
            );
            throw error;
        }
    }
    useEffect(() => {
        if (proposal && walletAPI) {
            handleCreateGAJsonLD();
        }
    }, [!!walletAPI, proposal]);

    const failureDetails = metadataFailure && (
        <MetadataFailureDetails
            anchor={metadataFailure.anchor}
            reportId={metadataFailure.reportId}
            error={metadataFailure.error}
            sx={{ mt: 2, textAlign: 'left' }}
        />
    );

    return (
        <Box
            display='flex'
            flexDirection='column'
            data-testid='information-storage-step'
        >
            <StepBox>
                <StepHeading
                    title='Information Storage Steps'
                    titleComponent='h2'
                />
                <Box sx={{ display: 'flex', justifyContent: 'center' }}>
                    <Button
                        variant='text'
                        size='extraLarge'
                        endIcon={
                            <img
                                src={ICONS.externalLinkIcon}
                                alt=''
                                width={17}
                                height={17}
                            />
                        }
                        onClick={openGuideAboutStoringInformation}
                    >
                        <Typography
                            variant='body1'
                            component='span'
                            fontWeight={500}
                            color='primary'
                        >
                            Read full guide
                        </Typography>
                    </Button>
                </Box>

                <Typography
                    variant='body1'
                    fontWeight={400}
                    textAlign={'center'}
                >
                    Download your file, save it to your chosen location, and
                    enter the URL of that location in step 3
                </Typography>

                <Box sx={{ my: 4 }}>
                    <Step
                        stepNumber={1}
                        label='Download this file'
                        componentsLayoutStyles={{
                            alignItems: { xxs: 'flex-start', lg: 'center' },
                            flexDirection: { xxs: 'column', lg: 'row' },
                        }}
                        component={
                            <Button
                                variant='outlined'
                                size='extraLarge'
                                startIcon={
                                    <img alt='' src={ICONS.download} />
                                }
                                sx={{
                                    width: 'fit-content',
                                    ml: { xxs: 0, lg: 1.75 },
                                    mt: { xxs: 1.5, lg: 0 },
                                }}
                                onClick={() => handleDownloadJsonLD()}
                                data-testid='download-button'
                            >
                                data.jsonld
                            </Button>
                        }
                    />
                    <Spacer y={6} />
                    <Step
                        stepNumber={2}
                        label='Save this file in a location that provides a public URL (ex. github)'
                    />
                    <Spacer y={6} />
                    <Step
                        stepNumber={3}
                        label='Paste the URL here'
                        component={
                            <PdfInput
                                label='URL'
                                placeholder='URL'
                                value={fileURL || ''}
                                dataTestId='url-input'
                                onChange={(e) =>
                                    handleURLChange(e.target.value)
                                }
                                errorMessage={urlError || undefined}
                                errorDataTestId='url-input-error-text'
                                helpfulText='Required'
                                helpfulTextDataTestId='required-url-input-text'
                                required
                                layoutStyles={{ mt: 1.5 }}
                            />
                        }
                    />
                </Box>
                <StepButtons
                    sx={{ mt: 0 }}
                    start={
                        <Button
                            variant='outlined'
                            size='extraLarge'
                            sx={stepButtonSx}
                            onClick={() => navigate(-1)}
                            data-testid='cancel-button'
                        >
                            Cancel
                        </Button>
                    }
                    end={
                        <Button
                            variant='contained'
                            size='extraLarge'
                            sx={stepButtonSx}
                            onClick={submitOnce}
                            // The checking dialog leaves it the focus, so
                            // Enter would press it again.
                            disabled={
                                !fileURL ||
                                urlError?.length > 0 ||
                                showCheckingDataModal ||
                                showGovernanceActionSubmittedModal
                            }
                            data-testid='submit-button'
                        >
                            Submit
                        </Button>
                    }
                />
            </StepBox>

            <CheckingDataModal open={showCheckingDataModal} />
            <ExternalDataNotMatchModal
                open={showExternalDataNotMatchModal}
                onClose={() => setShowExternalDataNotMatchModal(false)}
                buttonOneClick={handleGoToDataEdit}
                buttonTwoClick={() => {
                    setShowExternalDataNotMatchModal(false);
                    setShowCancelRegistrationModal(true);
                }}
            >
                {failureDetails}
            </ExternalDataNotMatchModal>
            <MetadataErrorModal
                status={metadataErrorStatus}
                open={metadataErrorStatus !== null}
                onClose={() => setMetadataErrorStatus(null)}
                buttonOneClick={handleGoToDataEdit}
                buttonTwoClick={() => {
                    setMetadataErrorStatus(null);
                    setShowCancelRegistrationModal(true);
                }}
            >
                {failureDetails}
            </MetadataErrorModal>
            <UrlErrorModal
                open={showUrlErrorModal}
                onClose={() => setShowUrlErrorModal(false)}
                buttonOneClick={handleGoToDataEdit}
                buttonTwoClick={() => {
                    setShowUrlErrorModal(false);
                    setShowCancelRegistrationModal(true);
                }}
            >
                {failureDetails}
            </UrlErrorModal>

            <CancelRegistrationModal
                open={showCancelRegistrationModal}
                onClose={() => setShowCancelRegistrationModal(false)}
            />

            <GovernanceActionSubmittedModal
                open={showGovernanceActionSubmittedModal}
                unrecordedTxHash={unrecordedTxHash}
            />

            <InsufficientBallanceModal
                open={showInsufficientBallanceModal}
                onClose={() => setShowInsufficientBallanceModal(false)}
                buttonOneClick={handleCloseSubmissionDialog}
            />
        </Box>
    );
};

export default InformationStorageStep;
