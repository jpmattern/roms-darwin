      MODULE biology_mod
      implicit none
!
      PRIVATE
      PUBLIC  :: biology
!
      CONTAINS
!
!***********************************************************************
      SUBROUTINE biology (ng,tile)
!***********************************************************************
      USE mod_param
      USE mod_forces
      USE mod_grid
      USE mod_ncparam
      USE mod_ocean
      USE mod_stepping
#if defined DIAGNOSTICS_BIO
      USE mod_diags
#endif
!
!  Imported variable declarations.
!
      integer, intent(in) :: ng, tile
!
!  Local variable declarations.
!
      character (len=*), parameter :: MyFile =                          &
     &  __FILE__
!
#include "tile.h"
!
!  Set header file name.
!
#if defined DISTRIBUTE
      IF (Lbiofile(iNLM)) THEN
#else /* DISTRIBUTE */
      IF (Lbiofile(iNLM).and.(tile.eq.0)) THEN
#endif /* DISTRIBUTE */
        Lbiofile(iNLM)=.FALSE.
        BIONAME(iNLM)=MyFile
      END IF
!
#if defined PROFILE
      CALL wclock_on (ng, iNLM, 15, __LINE__, MyFile)
#endif /* PROFILE */
      CALL darwin_tile  (ng, tile,                                      &
     &                   LBi, UBi, LBj, UBj, N(ng), NT(ng),             &
     &                   IminS, ImaxS, JminS, JmaxS,                    &
     &                   nstp(ng), nnew(ng),                            &
#if defined MASKING
     &                   GRID(ng) % rmask,                              &
#endif /* MASKING */
     &                   GRID(ng) % h,                                  &
     &                   GRID(ng) % Hz,                                 &
     &                   GRID(ng) % z_r,                                &
     &                   GRID(ng) % z_w,                                &
#if defined DAILY_SHORTWAVE
     &                   FORCES(ng) % srflx_avg,                        &
#endif /* DAILY_SHORTWAVE */
#if defined DARWIN_DUST_FORCING
     &                   FORCES(ng) % ironDust,                         &
#endif /* DARWIN_DUST_FORCING */
#if defined DARWIN_ATMOSPCO2_FORCING
     &                   FORCES(ng) % AtmosPCO2,                        &
#endif /* DARWIN_ATMOSPCO2_FORCING */
     &                   FORCES(ng) % srflx,                            &
#if defined BULK_FLUXES
     &                   FORCES(ng) % Uwind,                            &
     &                   FORCES(ng) % Vwind,                            &
#else /* BULK_FLUXES */
     &                   FORCES(ng) % sustr,                            &
     &                   FORCES(ng) % svstr,                            &
#endif /* BULK_FLUXES */
#if defined DARWIN_CARBON_EXTRAOUT
     &                   OCEAN(ng) % pH,                                &
     &                   OCEAN(ng) % CO2flx,                            &
     &                   OCEAN(ng) % pCO2,                              &
#endif
#if defined DARWIN_POMCLASS_FIXEDRATIO
     &                   OCEAN(ng) % PON,                               &
     &                   OCEAN(ng) % POP,                               &
     &                   OCEAN(ng) % POSi,                              &
     &                   OCEAN(ng) % POFe,                              &
#endif
#if defined DARWIN_CONSTRUCTION
     &                   FORCES(ng) % SpecIr,                           &
     &                   FORCES(ng) % avcos,                            &
#endif
#if defined DIAGNOSTICS_BIO
     &                   DIAGS(ng) % DiaBio3d,                          &
     &                   DIAGS(ng) % DiaBio4d,                          &
#endif
     &                   OCEAN(ng) % t)

#if defined PROFILE
      CALL wclock_off (ng, iNLM, 15, __LINE__, MyFile)
#endif /* PROFILE */
!
      RETURN
      END SUBROUTINE biology
!
!-----------------------------------------------------------------------
      SUBROUTINE darwin_tile  (ng, tile,                                &
     &                         LBi, UBi, LBj, UBj, UBk, UBt,            &
     &                         IminS, ImaxS, JminS, JmaxS,              &
     &                         nstp, nnew,                              &
#if defined MASKING
     &                         rmask,                                   &
#endif /* MASKING */
     &                         h,                                       &
     &                         Hz, z_r, z_w,                            &
#if defined DAILY_SHORTWAVE
     &                         srflx_avg,                               &
#endif /* DAILY_SHORTWAVE */
#if defined DARWIN_DUST_FORCING
     &                         ironDust,                                &
#endif /* DARWIN_DUST_FORCING */
#if defined DARWIN_ATMOSPCO2_FORCING
     &                         AtmosPCO2,                                &
#endif /* DARWIN_ATMOSPCO2_FORCING */
     &                         srflx,                                   &
#if defined BULK_FLUXES
     &                         Uwind, Vwind,                            &
#else /* BULK_FLUXES */
     &                         sustr, svstr,                            &
#endif /* BULK_FLUXES */
#if defined DARWIN_CARBON_EXTRAOUT
     &                         pH, CO2flx, pCO2,                        &
#endif
#if defined DARWIN_POMCLASS_FIXEDRATIO
     &                         PON, POP, POSi, POFe,                    &
#endif
#if defined DARWIN_CONSTRUCTION
     &                         SpecIr, avcos,                           &
#endif
#if defined DIAGNOSTICS_BIO
     &                         DiaBio3d,                                &
     &                         DiaBio4d,                                &
#endif
     &                         t)
!-----------------------------------------------------------------------
!
      USE mod_biology
      USE mod_scalars
      USE mod_darwin_sms
#if defined DARWIN_VERBOSE
      USE mod_parallel, only: Master
#endif
#if defined DARWIN_DUMP_TILE
      USE mod_iounits, only: usrout, USRname, stdout
      USE mod_ncparam, only: Vname, idTvar
#endif
!
!  Imported variable declarations.
!
      integer, intent(in) :: ng, tile
      integer, intent(in) :: LBi, UBi, LBj, UBj, UBk, UBt
      integer, intent(in) :: IminS, ImaxS, JminS, JmaxS
      integer, intent(in) :: nstp, nnew

#if defined ASSUMED_SHAPE
# if defined MASKING
      real(r8), intent(in) :: rmask(LBi:,LBj:)
# endif /* MASKING */
      real(r8), intent(in) :: h(LBi:,LBj:)
      real(r8), intent(in) :: Hz(LBi:,LBj:,:)
      real(r8), intent(in) :: z_r(LBi:,LBj:,:)
      real(r8), intent(in) :: z_w(LBi:,LBj:,0:)
# if defined DAILY_SHORTWAVE
      real(r8), intent(in) :: srflx_avg(LBi:,LBj:)
# endif /* DAILY_SHORTWAVE */
# if defined DARWIN_DUST_FORCING
      real(r8), intent(in) :: ironDust(LBi:,LBj:)
# endif /* DARWIN_DUST_FORCING */
# if defined DARWIN_ATMOSPCO2_FORCING
      real(r8), intent(in) :: AtmosPCO2(LBi:,LBj:)
# endif /* DARWIN_ATMOSPCO2_FORCING */
      real(r8), intent(in) :: srflx(LBi:,LBj:)
# if defined BULK_FLUXES
      real(r8), intent(in) :: Uwind(LBi:,LBj:)
      real(r8), intent(in) :: Vwind(LBi:,LBj:)
# else /* BULK_FLUXES */
      real(r8), intent(in) :: sustr(LBi:,LBj:)
      real(r8), intent(in) :: svstr(LBi:,LBj:)
# endif /* BULK_FLUXES */
# if defined DARWIN_CARBON_EXTRAOUT
      real(r8), intent(inout) :: pH(LBi:,LBj:,:)
      real(r8), intent(inout) :: CO2flx(LBi:,LBj:)
      real(r8), intent(inout) :: pCO2(LBi:,LBj:,:)
# endif
# if defined DARWIN_POMCLASS_FIXEDRATIO
      real(r8), intent(inout) :: PON(LBi:,LBj:,:)
      real(r8), intent(inout) :: POP(LBi:,LBj:,:)
      real(r8), intent(inout) :: POSi(LBi:,LBj:,:)
      real(r8), intent(inout) :: POFe(LBi:,LBj:,:)
# endif
# if defined DARWIN_CONSTRUCTION
      real(r8), intent(in) :: SpecIr(LBi:,LBj:,:)
      real(r8), intent(in) :: avcos(LBi:,LBj:,:)
# endif
# ifdef DIAGNOSTICS_BIO
      real(r8), intent(inout) :: DiaBio3d(LBi:,LBj:,:,:)
      real(r8), intent(inout) :: DiaBio4d(LBi:,LBj:,:,:,:)
# endif
      real(r8), intent(inout) :: t(LBi:,LBj:,:,:,:)
#else /* ASSUMED_SHAPE */
# if defined MASKING
      real(r8), intent(in) :: rmask(LBi:UBi,LBj:UBj)
# endif /* MASKING */
      real(r8), intent(in) :: h(LBi:UBi,LBj:UBj)
      real(r8), intent(in) :: Hz(LBi:UBi,LBj:UBj,UBk)
      real(r8), intent(in) :: z_r(LBi:UBi,LBj:UBj,UBk)
      real(r8), intent(in) :: z_w(LBi:UBi,LBj:UBj,0:UBk)
# if defined DAILY_SHORTWAVE
      real(r8), intent(in) :: srflx_avg(LBi:UBi,LBj:UBj)
# endif /* DAILY_SHORTWAVE */
# if defined DARWIN_DUST_FORCING
      real(r8), intent(in) :: ironDust(LBi:UBi,LBj:UBj)
# endif /* DARWIN_DUST_FORCING */
# if defined DARWIN_ATMOSPCO2_FORCING
      real(r8), intent(in) :: AtmosPCO2(LBi:UBi,LBj:UBj)
# endif /* DARWIN_ATMOSPCO2_FORCING */
      real(r8), intent(in) :: srflx(LBi:UBi,LBj:UBj)
# if defined BULK_FLUXES
      real(r8), intent(in) :: Uwind(LBi:UBi,LBj:UBj)
      real(r8), intent(in) :: Vwind(LBi:UBi,LBj:UBj)
# else /* BULK_FLUXES */
      real(r8), intent(in) :: sustr(LBi:UBi,LBj:UBj)
      real(r8), intent(in) :: svstr(LBi:UBi,LBj:UBj)
# endif /* BULK_FLUXES */
# if defined DARWIN_CARBON_EXTRAOUT
      real(r8), intent(inout) :: pH(LBi:UBi,LBj:UBj,UBk)
      real(r8), intent(inout) :: CO2flx(LBi:UBi,LBj:UBj)
      real(r8), intent(inout) :: pCO2(LBi:UBi,LBj:UBj,UBk)
# endif
# if defined DARWIN_POMCLASS_FIXEDRATIO
      real(r8), intent(inout) :: PON(LBi:UBi,LBj:UBj,UBk)
      real(r8), intent(inout) :: POP(LBi:UBi,LBj:UBj,UBk)
      real(r8), intent(inout) :: POSi(LBi:UBi,LBj:UBj,UBk)
      real(r8), intent(inout) :: POFe(LBi:UBi,LBj:UBj,UBk)
# endif
# if defined DARWIN_CONSTRUCTION
      real(r8), intent(in) :: SpecIr(LBi:UBi,LBj:UBj,nlam)
      real(r8), intent(in) :: avcos(LBi:UBi,LBj:UBj,nlam)
# endif
# ifdef DIAGNOSTICS_BIO
      real(r8), intent(inout) :: DiaBio3d(LBi:UBi,LBj:UBj,UBk,NDbio3d)
      real(r8), intent(inout) :: DiaBio4d(LBi:UBi,LBj:UBj,UBk,nplank,   &
     &  NDbio4d)
# endif
      real(r8), intent(inout) :: t(LBi:UBi,LBj:UBj,UBk,3,UBt)
#endif /* ASSUMED_SHAPE */
!
!  Local variable declarations.
!
      integer :: Iter, i, ibio, isink, itime, itrc, iTrcMax, j, k, ks
      integer :: bstp, bnew

      character (len=*), parameter :: MyFile =                         &
     &  __FILE__

      real(r8), parameter :: MinVal = 1.0e-6_r8

      real(r8) :: cff
      real(r8), dimension(NT(ng),2) :: BioTrc
      real(r8), dimension(NT(ng),N(ng),IminS:ImaxS) :: Bio
      real(r8), dimension(NT(ng),N(ng),IminS:ImaxS) :: Bio_old
      real(r8), dimension(IminS:ImaxS,N(ng)) :: Hz_inv
      real(r8), dimension(IminS:ImaxS,N(ng)) :: Hz_inv2
      real(r8), dimension(IminS:ImaxS,N(ng)) :: Hz_inv3
      real(r8), dimension(nlam,N(ng),IminS:ImaxS) :: PAR
      real(r8), dimension(IminS:ImaxS) :: PARsur
      real(r8), dimension(IminS:ImaxS,N(ng)) :: drF

      real(r8), dimension(darwin_nDiag,N(ng),IminS:ImaxS) :: diags
#if defined DIAGNOSTICS_BIO
      real(r8), dimension(nplank,NDbio4d,N(ng),IminS:ImaxS) :: diags4d
#endif /* DIAGNOSTICS_BIO */
      real(r8), dimension(nplank,N(ng),IminS:ImaxS) :: photoTempFunc
      real(r8), dimension(nplank,N(ng),IminS:ImaxS) :: grazTempFunc
      real(r8), dimension(IminS:ImaxS,N(ng)) :: reminTempFunc,          &
     &  mortTempFunc, mort2TempFunc, uptakeTempFunc
#if defined DARWIN_FUTURE
      real(r8), dimension(IminS:ImaxS,N(ng)) :: hetTempFunc
      real(r8), dimension(IminS:ImaxS,N(ng)) :: omegaCl
#endif
      real(r8), dimension(IminS:ImaxS,N(ng)) :: freefe
#if defined DARWIN_PLANK_BUOYCTRL
      real(r8), dimension(nplank,N(ng),IminS:ImaxS) :: limitnut_save
      real(r8), dimension(nplank,N(ng),IminS:ImaxS) :: limitlight_save
#endif

      !TODO read this somewhere
      real(r8), dimension(IminS:ImaxS,JminS:JmaxS) :: inputFe
#if defined DARWIN_DUMP_TILE
      integer :: io_err
      character (len=256) :: io_errmsg
      character (len=16) :: DumpVname
      character (len=*), parameter :: DumpFmt =                        &
     &  '(a3,1x,i8,1x,f14.6,1x,i3,1x,i4,1x,i4,1x,i4,1x,i4,1x,a16,1x,'// &
     &  'es24.16)'
#endif
#include "set_bounds.h"
#if defined DIAGNOSTICS_BIO
!
!-----------------------------------------------------------------------
! If appropriate, initialize time-averaged diagnostic arrays.
!-----------------------------------------------------------------------
!
      IF (((iic(ng).gt.ntsDIA(ng)).and.                                 &
     &     (MOD(iic(ng),nDIA(ng)).eq.1)).or.                            &
     &    ((iic(ng).ge.ntsDIA(ng)).and.(nDIA(ng).eq.1)).or.             &
     &    ((nrrec(ng).gt.0).and.(iic(ng).eq.ntstart(ng)))) THEN
        DO itrc=1,NDbio3d
          DO k=1,N(ng)
            DO j=Jstr,Jend
              DO i=Istr,Iend
                DiaBio3d(i,j,k,itrc)=0.0_r8
              END DO
            END DO
          END DO
        END DO
        DO itrc=1,NDbio4d
          DO ibio=1,nplank
            DO k=1,N(ng)
              DO j=Jstr,Jend
                DO i=Istr,Iend
                  DiaBio4d(i,j,k,ibio,itrc)=0.0_r8
                END DO
              END DO
            END DO
          END DO
        END DO
      END IF
#endif /* DIAGNOSTICS_BIO */
!
!  If this is not a biology time-step return; otherwise, update the
!  time-stepping accordingly
!
    IF (MOD(iic(ng)-1,ndtbio(ng)).eq.0) THEN
      bstp=nstp
      bnew=nnew
    ELSE
      RETURN
    END IF
!
#if defined DARWIN_DUMP_TILE
# include "darwin_dump_input.h"
#endif
!
!  Compute inverse thickness to avoid repeated divisions.
!
      J_LOOP : DO j=Jstr,Jend
        DO k=1,N(ng)
          DO i=Istr,Iend
            Hz_inv(i,k)=1.0_r8/Hz(i,j,k)
          END DO
        END DO
        DO k=1,N(ng)-1
          DO i=Istr,Iend
            Hz_inv2(i,k)=1.0_r8/(Hz(i,j,k)+Hz(i,j,k+1))
          END DO
        END DO
        DO k=2,N(ng)-1
          DO i=Istr,Iend
            Hz_inv3(i,k)=1.0_r8/(Hz(i,j,k-1)+Hz(i,j,k)+Hz(i,j,k+1))
          END DO
        END DO
!
!  Set diags to zero.
!
        diags(:,:,:)=0.0_r8
#if defined DIAGNOSTICS_BIO
        diags4d(:,:,:,:)=0.0_r8
#endif /* DIAGNOSTICS_BIO */
!
! initialize drF variable
!
        DO k=1,N(ng)
          DO i=Istr,Iend
            drF(i,k) = z_w(i,j,k)-z_w(i,j,k-1)
          END DO
        END DO
!
!  Extract biological variables from tracer arrays, place them into
!  scratch arrays, and restrict their values to be positive definite.
!  At input, all tracers (index bnew) from predictor step have
!  transport units (m Tunits) since we do not have yet the new
!  values for zeta and Hz. These are known after the 2D barotropic
!  time-stepping.
!
        DO itrc=1,NBT
          ibio=idbio(itrc)
          DO k=1,N(ng)
            DO i=Istr,Iend
              Bio_old(ibio,k,i)=MAX(0.0_r8,t(i,j,k,bstp,ibio))
              Bio(ibio,k,i)=Bio_old(ibio,k,i)
            END DO
          END DO
        END DO
!
!  Extract potential temperature and salinity.
!
        DO k=1,N(ng)
          DO i=Istr,Iend
            Bio(itemp,k,i)=t(i,j,k,bstp,itemp)
            Bio(isalt,k,i)=t(i,j,k,bstp,isalt)
          END DO
        END DO
#if defined DARWIN_VERBOSE_NUT || defined DARWIN_VERBOSE_PLANK
        IF (j==DARWIN_VERBOSE_J.and.DARWIN_VERBOSE_I.ge.Istr.and.DARWIN_VERBOSE_I.le.Iend) THEN
          i=DARWIN_VERBOSE_I
          k=DARWIN_VERBOSE_K
          write(*,'(2a,3(i0,a))') 'DARWIN_VERBOSE',                     &
     &      ' reporting values at (',i,',',j,',',k,')'
# if defined DARWIN_VERBOSE_NUT
          write(*,'(a20,f18.12)') 'initial DIC = ',Bio(iDIC,k,i)
          write(*,'(a20,f18.12)') 'initial NH4 = ',Bio(iNH4,k,i)
          write(*,'(a20,f18.12)') 'initial NO2 = ',Bio(iNO2,k,i)
          write(*,'(a20,f18.12)') 'initial NO3 = ',Bio(iNO3,k,i)
# endif
        END IF
#endif
!
!  Calculate surface Photosynthetically Available Radiation (PAR).  The
!  net shortwave radiation is scaled back to Watts/m2 and multiplied by
!  the fraction that is photosynthetically available, PARfrac.
!
        DO i=Istr,Iend
#if defined LET_THERE_BE_LIGHT
          PARsur(i)=100.0_r8
#else /* LET_THERE_BE_LIGHT */
# if defined DAILY_SHORTWAVE
!  srflx_avg is used only for biology and is not rescaled
!  by rho0*Cp on input in inp_par.F or darwin_inp.h.
!  It does not need to be rescaled back to W/m2 here.
          PARsur(i)=PARfrac(ng)*srflx_avg(i,j)
# else /* DAILY_SHORTWAVE */
          PARsur(i)=PARfrac(ng)*srflx(i,j)*rho0*Cp
# endif /* DAILY_SHORTWAVE */
#endif /* LET_THERE_BE_LIGHT */
        END DO
#if defined DARWIN_DUST_FORCING
        DO i=Istr,Iend
          inputFe(i,j)=ironDust(i,j)
        END DO
#elif defined DARWIN_INPUTFE
!
!
!
        DO i=Istr,Iend
          inputFe(i,j)=DARWIN_INPUTFE
        END DO
#else
        DO i=Istr,Iend
          inputFe(:,j)=0.0_r8
        END DO
#endif
        freefe(:,:)=0.0_r8

#if defined DARWIN_VERBOSE_LIGHT
        IF (j==DARWIN_VERBOSE_J.and.DARWIN_VERBOSE_I.ge.Istr.and.DARWIN_VERBOSE_I.le.Iend) THEN
          i=DARWIN_VERBOSE_I
          write(*,'(3x,a,i0,a,i0,a)') 'light at (',i,',',j,')'
          DO k=N(ng),1,-1
            write(*,'(3x,a,f9.2,a,99f11.7)')                            &
     &        'depth:',0.5_r8*(z_w(i,j,k)+z_w(i,j,k-1)),                &
     &        ' PAR: ',PAR(:,k,i)
          END DO
        END IF
#endif
!
!  light
!
        CALL light(tile, ng, j, IminS, ImaxS, drF, PAR, PARsur, Bio)
#if defined DARWIN_VERBOSE_LIGHT
        IF (j==DARWIN_VERBOSE_J.and.DARWIN_VERBOSE_I.ge.Istr.and.DARWIN_VERBOSE_I.le.Iend) THEN
          i=DARWIN_VERBOSE_I
          write(*,'(3x,a,i0,a,i0,a)') 'light at (',i,',',j,')'
          DO k=N(ng),1,-1
            write(*,'(3x,a,f9.2,a,99f11.7)')                            &
     &        'depth:',0.5_r8*(z_w(i,j,k)+z_w(i,j,k-1)),                &
     &        ' PAR: ',PAR(:,k,i)
          END DO
        END IF
#endif
#if defined DARWIN_CONSTRUCTION && defined DARWIN_VERBOSE_CONSTRUCTION
        IF (j==DARWIN_VERBOSE_J.and.DARWIN_VERBOSE_I.ge.Istr.and.DARWIN_VERBOSE_I.le.Iend) THEN
          i=DARWIN_VERBOSE_I
          write(*,'(3x,a,i0,a,i0,a)') 'avcos at (',i,',',j,')'
          DO ibio=1,nlam
            write(*,'(3x,a,i3,a,99f11.7)')                              &
     &        'l:',ibio,                                                &
     &        ' avcos: ',avcos(i,j,ibio)
          END DO
        END IF
#endif
!
!  DIC
!
        CALL surfforcing(tile, ng, j, IminS, ImaxS, Bio,                &
     &    LBi, LBj,                                                     &
#if ! defined ASSUMED_SHAPE
     &    UBi, UBj,                                                     &
#endif /* ! ASSUMED_SHAPE */
#if defined MASKING
     &    rmask,                                                        &
#endif /* MASKING */
#if defined BULK_FLUXES
     &    Uwind, Vwind,                                                 &
#else /* BULK_FLUXES */
     &    sustr, svstr,                                                 &
#endif /* BULK_FLUXES */
#if defined DARWIN_CARBON_EXTRAOUT
!     &    pH(:,j,:), pCO2(:,j,:), CO2flx(:,j),                          &
     &    pH, pCO2, CO2flx,                                             &
#endif /* DARWIN_CARBON_EXTRAOUT */
#if defined DARWIN_ATMOSPCO2_FORCING
     &    AtmosPCO2,                                                    &
#endif /* DARWIN_ATMOSPCO2_FORCING */
#if defined DARWIN_FUTURE
     &    omegaCl,                                                      &
#endif
     &    drF, diags)
!
#if defined DARWIN_RADIV2
!
!  sediment (bottom boundary, no k-loop -- flux only applies at k=1)
!
        CALL darwin_sediment_tile(tile, ng, j, IminS, ImaxS, Bio,       &
     &    LBi, LBj,                                                     &
#if ! defined ASSUMED_SHAPE
     &    UBi, UBj,                                                     &
#endif /* ! ASSUMED_SHAPE */
#if defined MASKING
     &    rmask,                                                        &
#endif /* MASKING */
     &    drF)
#endif /* DARWIN_RADIV2 */
!
!  iron
!
        CALL darwin_fe_chem(tile, ng, IminS, ImaxS, Bio,                &
     &    inputFe(:,j), freefe,                                         &
     &    diags)
        CALL darwin_fe_chem2(tile, ng, IminS, ImaxS, Bio,               &
     &    inputFe(:,j), freefe, h(:,j),                                 &
#if defined DARWIN_VERBOSE_IFET
     &  j,                                                              &
#endif
     &    drF, diags)
!
!  plankton
!
        CALL tempfunc(tile, ng, IminS, ImaxS, Bio,                      &
     &    photoTempFunc, grazTempFunc, reminTempFunc, mortTempFunc,     &
     &    mort2TempFunc, uptakeTempFunc,                                &
#if defined DARWIN_FUTURE
     &    hetTempFunc,                                                 &
#endif
     &    diags)
#if defined PROFILE
        CALL wclock_on (ng, iNLM, 43, __LINE__, MyFile)
#endif /* PROFILE */
        CALL darwin_plankton_tile(tile, ng, IminS, ImaxS, Bio, PAR,     &
#if defined DARWIN_VERBOSE_PLANK_OLD || defined DARWIN_VERBOSE_PLANK || defined DARWIN_DEBUG
     &    j,                                                            &
#endif
#if defined DARWIN_PLANK_BUOYCTRL
     &    limitnut_save, limitlight_save,                               &
#endif
     &    photoTempFunc, reminTempFunc, uptakeTempFunc,                 &
     &    grazTempFunc, mortTempFunc, mort2TempFunc,                    &
#if defined DARWIN_FUTURE
     &    hetTempFunc, omegaCl,                                        &
#endif
#if defined DIAGNOSTICS_BIO
     &    diags, diags4d)
#else
     &    diags)
#endif /* DIAGNOSTICS_BIO */
#if defined PROFILE
        CALL wclock_off (ng, iNLM, 43, __LINE__, MyFile)
#endif /* PROFILE */
!
!  sinking
!
#if defined DARWIN_ROMSSINKING
        CALL sinking(tile, ng, j, IminS, ImaxS, LBi, LBj,               &
#if ! defined ASSUMED_SHAPE
     &    UBi, UBj, UBk,                                                &
#endif
#if defined DARWIN_PLANK_BUOYCTRL
     &    limitnut_save, limitlight_save,                               &
#endif
     &    Hz, Hz_inv, Hz_inv2, Hz_inv3, z_w, Bio)
#else
# error "No other sinking schemes implemented, use DARWIN_ROMSSINKING"
#endif
!
!  iron
!  re-apply free iron limit to FeT
!
        CALL darwin_fe_chem(tile, ng, IminS, ImaxS, Bio,                &
     &    inputFe(:,j), freefe,                                         &
     &    diags)

#if defined DARWIN_POMCLASS_FIXEDRATIO
!
!  PON/POP/POSi/POFe are not tracers under DARWIN_POMCLASS_FIXEDRATIO (see
!  darwin_mod.h) -- compute them here, after sinking, as output-only
!  derived fields from the final per-class POC and the fixed ratios, the
!  same way DARWIN_CARBON_EXTRAOUT computes pH/pCO2/CO2flx.
!
        DO k=1,N(ng)
          DO i=Istr,Iend
            PON(i,j,k) =SUM(Bio(iPOC:iPOC+npom-1,k,i)*R_NC_pom(:,ng))
            POP(i,j,k) =SUM(Bio(iPOC:iPOC+npom-1,k,i)*R_PC_pom(:,ng))
            POSi(i,j,k)=SUM(Bio(iPOC:iPOC+npom-1,k,i)*R_SiC_pom(:,ng))
            POFe(i,j,k)=SUM(Bio(iPOC:iPOC+npom-1,k,i)*R_FeC_pom(:,ng))
          END DO
        END DO
#endif
#if defined DARWIN_TOTAL_CHLOROPHYLL
!
!  sum up all chlorophyll
!
        DO k=1,N(ng)
          DO i=Istr,Iend
            Bio(iTChl,k,i)=0.0_r8
          END DO
        END DO
        DO ibio=iChl,eChl
          DO k=1,N(ng)
            DO i=Istr,Iend
              Bio(iTChl,k,i)=Bio(iTChl,k,i)+Bio(ibio,k,i)
            END DO
          END DO
        END DO
#endif
#if defined DIAGNOSTICS_BIO
!
!-----------------------------------------------------------------------
! Copy information from diags/diags4d into ROMS diagnostic arrays.
! All diagnostics are accumulated here regardless of Dout; Dout only
! controls which ones are actually written to the diagnostics NetCDF
! file (see def_diags.F/wrt_diags.F).
!-----------------------------------------------------------------------
!
        DO itrc=1,NDbio4d
          DO ibio=1,nplank
            DO k=1,N(ng)
              DO i=Istr,Iend
#if defined MASKING
                DiaBio4d(i,j,k,ibio,itrc)=DiaBio4d(i,j,k,ibio,itrc)     &
     &           +diags4d(ibio,itrc,k,i)*rmask(i,j)
#else
                DiaBio4d(i,j,k,ibio,itrc)=DiaBio4d(i,j,k,ibio,itrc)     &
     &           +diags4d(ibio,itrc,k,i)
#endif
              END DO
            END DO
          END DO
        END DO
        DO itrc=1,NDbio3d
          DO k=1,N(ng)
            DO i=Istr,Iend
#if defined MASKING
              DiaBio3d(i,j,k,itrc)=DiaBio3d(i,j,k,itrc)                 &
     &          +diags(itrc,k,i)*rmask(i,j)
#else
              DiaBio3d(i,j,k,itrc)=DiaBio3d(i,j,k,itrc)+diags(itrc,k,i)
#endif
            END DO
          END DO
        END DO
#endif /*DIAGNOSTICS_BIO*/
#if defined DARWIN_VERBOSE_NUT || defined DARWIN_VERBOSE_PLANK
        IF (j==DARWIN_VERBOSE_J.and.DARWIN_VERBOSE_I.ge.Istr.and.DARWIN_VERBOSE_I.le.Iend) THEN
          i=DARWIN_VERBOSE_I
          k=DARWIN_VERBOSE_K
# if defined DARWIN_VERBOSE_NUT
          write(*,'(a20,f18.12)') 'final DIC = ',Bio(iDIC,k,i)
          write(*,'(a20,f18.12)') 'final NH4 = ',Bio(iNH4,k,i)
          write(*,'(a20,f18.12)') 'final NO2 = ',Bio(iNO2,k,i)
          write(*,'(a20,f18.12)') 'final NO3 = ',Bio(iNO3,k,i)
# endif
        END IF
#endif /*DARWIN_VERBOSE_NUT || DARWIN_VERBOSE_PLANK*/
!
!-----------------------------------------------------------------------
!  Update global tracer variables: Add increment due to BGC processes
!  to tracer array in time index "bnew". Index "bnew" is solution after
!  advection and mixing and has transport units (m Tunits) hence the
!  increment is multiplied by Hz.  Notice that we need to subtract
!  original values "Bio_old" at the top of the routine to just account
!  for the concentractions affected by BGC processes. This also takes
!  into account any constraints (non-negative concentrations, carbon
!  concentration range) specified before entering BGC kernel. If "Bio"
!  were unchanged by BGC processes, the increment would be exactly
!  zero. Notice that final tracer values, t(:,:,:,bnew,:) are not
!  bounded >=0 so that we can preserve total inventory of nutrients
!  when advection causes tracer concentration to go negative.
!-----------------------------------------------------------------------
!
        DO itrc=1,NBT
          ibio=idbio(itrc)
          DO k=1,N(ng)
            DO i=Istr,Iend
              cff=Bio(ibio,k,i)-Bio_old(ibio,k,i)
#if defined MASKING
              cff=cff*rmask(i,j)
#endif
              t(i,j,k,bnew,ibio)=t(i,j,k,bnew,ibio)+cff*Hz(i,j,k)
            END DO
          END DO
        END DO

      END DO J_LOOP
!
#if defined DARWIN_DUMP_TILE
# include "darwin_dump_output.h"
#endif
!
      RETURN
      END SUBROUTINE darwin_tile

      END MODULE biology_mod
