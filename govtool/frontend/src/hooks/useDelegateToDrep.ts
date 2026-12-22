import { useCallback, useState } from "react";

import { useCardano, useSnackbar } from "@context";
import { useGetVoterInfo, useTranslation, useWalletErrorModal } from "@hooks";
import { CertificatesBuilder } from "@emurgo/cardano-serialization-lib-asmjs";

export const useDelegateTodRep = () => {
  const {
    buildSignSubmitConwayCertTx,
    buildVoteDelegationCert,
    buildDRepRetirementCert,
    buildStakeKeyRegCert,
    isStakeKeyRegistered,
  } = useCardano();
  const { t } = useTranslation();
  const { addSuccessAlert, addErrorAlert } = useSnackbar();
  const openWalletErrorModal = useWalletErrorModal();
  const { voter } = useGetVoterInfo();

  const [isDelegating, setIsDelegating] = useState<string | null>(null);

  /**
   * dRepId is a DRep's hash (or an automated option's id), which also keys
   * the pending transaction; isScriptBased says which kind of DRep the hash
   * names, so pass the DRep row's.
   */
  const delegate = useCallback(
    async (
      dRepId: string | undefined,
      options?: { isScriptBased?: boolean },
    ) => {
      if (!dRepId) return;
      setIsDelegating(dRepId);
      try {
        // Null when the provider does not know it; the refund cannot be built
        // without it.
        const deposit = voter?.deposit;
        if (voter?.isRegisteredAsSoleVoter && !deposit) {
          throw new Error(t("errors.appCannotGetDeposit"));
        }
        const certBuilder = CertificatesBuilder.new();

        if (voter?.isRegisteredAsSoleVoter && deposit) {
          const retirementCert = await buildDRepRetirementCert(
            deposit.toString(),
          );
          certBuilder.add(retirementCert);
        }

        if (!isStakeKeyRegistered()) {
          const stakeKeyRegCert = await buildStakeKeyRegCert();
          certBuilder.add(stakeKeyRegCert);
        }

        const voteDelegationCert = await buildVoteDelegationCert(dRepId, options);
        certBuilder.add(voteDelegationCert);

        await buildSignSubmitConwayCertTx({
          certBuilder,
          type: "delegate",
          resourceId: dRepId,
          voter,
        });
        // eslint-disable-next-line @typescript-eslint/no-explicit-any
      } catch (error: any) {
        openWalletErrorModal({
          error: error?.message ? error.message : JSON.stringify(error),
          dataTestId: "delegate-transaction-error-modal",
        });
      } finally {
        setIsDelegating(null);
      }
    },
    [
      addErrorAlert,
      addSuccessAlert,
      buildDRepRetirementCert,
      buildSignSubmitConwayCertTx,
      buildStakeKeyRegCert,
      buildVoteDelegationCert,
      isStakeKeyRegistered,
      t,
      voter,
      voter?.deposit,
      voter?.isRegisteredAsSoleVoter,
    ],
  );

  return {
    delegate,
    isDelegating,
  };
};
