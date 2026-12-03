            absT = ABS(Bio(itemp))

!  Under DARWIN_POMCLASS, POC/PIC/PON/POP are not single scalar
!  tracers but npom contiguous size/density classes, each with its
!  own sinking velocity -- sum across classes into one aggregate
!  flux, the same move already made below for living plankton.
!  PIC (calcite) always stays scalar, with or without POMCLASS.
#if defined DARWIN_POMCLASS
            fluxPOC = SUM(Wbio(iPOC:iPOC+npom-1,ng)*                   &
     &        MAX(0.0_r8,Bio(iPOC:iPOC+npom-1)))
#else
            fluxPOC = Wbio(iPOC,ng)*MAX(0.0_r8,Bio(iPOC))
#endif
            fluxPIC = Wbio(iPIC,ng)*MAX(0.0_r8,Bio(iPIC))
#if defined DARWIN_POMCLASS_FIXEDRATIO
!  PON/POP are not tracers under FIXEDRATIO -- derive their flux
!  per-class from POC flux via the fixed N:C/P:C ratios.
            fluxPON = SUM(Wbio(iPOC:iPOC+npom-1,ng)*                   &
     &        MAX(0.0_r8,Bio(iPOC:iPOC+npom-1))*R_NC_pom(:,ng))
            fluxPOP = SUM(Wbio(iPOC:iPOC+npom-1,ng)*                   &
     &        MAX(0.0_r8,Bio(iPOC:iPOC+npom-1))*R_PC_pom(:,ng))
#elif defined DARWIN_POMCLASS
            fluxPON = SUM(Wbio(iPON:iPON+npom-1,ng)*                   &
     &        MAX(0.0_r8,Bio(iPON:iPON+npom-1)))
            fluxPOP = SUM(Wbio(iPOP:iPOP+npom-1,ng)*                   &
     &        MAX(0.0_r8,Bio(iPOP:iPOP+npom-1)))
#else
            fluxPON = Wbio(iPON,ng)*MAX(0.0_r8,Bio(iPON))
            fluxPOP = Wbio(iPOP,ng)*MAX(0.0_r8,Bio(iPOP))
#endif

            flxplnkC = 0.0_r8
            flxplnkN = 0.0_r8
            flxplnkP = 0.0_r8
            DO ip=1,nplank
              flx = Wbio(ic_+ip-1,ng)*MAX(0.0_r8,Bio(ic_+ip-1))
#if defined DARWIN_NQUOTA
              Qn = MAX(BioMin(ng)*R_NC(ip,ng), Bio(in_+ip-1)) /         &
     &             MAX(BioMin(ng), Bio(ic_+ip-1))
#else
              Qn = R_NC(ip,ng)
#endif
#if defined DARWIN_PQUOTA
              Qp = MAX(BioMin(ng)*R_PC(ip,ng), Bio(ip_+ip-1)) /         &
     &             MAX(BioMin(ng), Bio(ic_+ip-1))
#else
              Qp = R_PC(ip,ng)
#endif
              flxplnkC = flxplnkC + flx
              flxplnkN = flxplnkN + flx*Qn
              flxplnkP = flxplnkP + flx*Qp
            END DO

!  RADIv2 sediment-flux metamodel (fitted regression, van der Zant et
!  al. 2026); positive fluxes are a source into the bottom water cell.
            DICFsediment = sed_globala1 + sed_globalb1*absT +          &
     &        sed_globalc1*omegaC0 +                                    &
     &        sed_globald1*(fluxPOC+flxplnkC) +                         &
     &        sed_globale1*fluxPIC
            ALKFsediment = sed_globala2 + sed_globalb2*absT +          &
     &        sed_globalc2*omegaC0 +                                    &
     &        sed_globald2*(fluxPOC+flxplnkC) +                         &
     &        sed_globale2*fluxPIC
            O2Fsediment = sed_globala3 + sed_globalb3*absT +           &
     &        sed_globalc3*omegaC0 +                                    &
     &        sed_globald3*(fluxPOC+flxplnkC) +                         &
     &        sed_globale3*fluxPIC
            NO3Fsediment = sed_globala4 +                              &
     &        sed_globalb4*(fluxPON+flxplnkN) +                         &
     &        sed_globalc4*DICFsediment +                               &
     &        sed_globald4*O2Fsediment +                                &
     &        sed_globale4*(absT*DICFsediment) +                        &
     &        sed_globalf4*(absT*O2Fsediment) +                         &
     &        sed_globalg4*(DICFsediment*O2Fsediment)
            PO4Fsediment = sed_globala5 + sed_globalb5*absT +          &
     &        sed_globalc5*omegaC0 +                                    &
     &        sed_globald5*(fluxPOP+flxplnkP) +                         &
     &        sed_globale5*fluxPIC
            NH4Fsediment = sed_globala6 + sed_globalb6*absT +          &
     &        sed_globalc6*omegaC0 +                                    &
     &        sed_globald6*(fluxPON+flxplnkN) +                         &
     &        sed_globale6*fluxPIC

!  Bottom-only fluxes, converted from an areal rate (mmol m^-2 s^-1)
!  to a volumetric tendency by dividing by the bottom cell's
!  thickness (Hz).
            Bio(iDIC) = Bio(iDIC) + dtbio(ng)*DICFsediment/Hz
            Bio(iALK) = Bio(iALK) + dtbio(ng)*ALKFsediment/Hz
            Bio(iO2)  = Bio(iO2)  + dtbio(ng)*O2Fsediment/Hz
            Bio(iNO3) = Bio(iNO3) + dtbio(ng)*NO3Fsediment/Hz
            Bio(iPO4) = Bio(iPO4) + dtbio(ng)*PO4Fsediment/Hz
            Bio(iNH4) = Bio(iNH4) + dtbio(ng)*NH4Fsediment/Hz
