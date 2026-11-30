            absT = ABS(Bio(itemp))

            fluxPOC = Wbio(iPOC,ng)*MAX(0.0_r8,Bio(iPOC))
            fluxPIC = Wbio(iPIC,ng)*MAX(0.0_r8,Bio(iPIC))
            fluxPON = Wbio(iPON,ng)*MAX(0.0_r8,Bio(iPON))
            fluxPOP = Wbio(iPOP,ng)*MAX(0.0_r8,Bio(iPOP))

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
