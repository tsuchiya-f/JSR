cc------------------------------------------------------------
ccc
ccc Get paremeter values for Jupiter's Trapped Electron Model
ccc Ref: Table4 of D&G model
ccc
ccc subroutine dg_get_param(L,a,b,c,D)
ccc input : L ... L-value (from 1.089 to 16.0)
ccc output: a(4),b(4),c(4),D(2)
ccc------------------------------------------------------------
c
      subroutine dg_get_param(L,a,b,c,D)
c
      implicit real*8 (a-h,o-z)
      real*8 a(4),b(4),c(4),D(2),L
      parameter (m=21)
      real*8 a0(m,4),b0(m,4),c0(m,4),D0(m,2),L0(m)
c
      data L0 /1.089, 1.55, 1.75, 1.90, 2.00,
     +         2.10,  2.40, 2.60, 2.80, 2.85,
     +         3.20,  3.60, 5.20, 6.20, 7.20,
     +         9.00,  10.5, 11.0, 12.0, 14.0,
     +         16.0/
      data a0 /6.06, 6.90, 7.34, 7.00, 7.36,
     +         7.29, 7.31, 7.33, 7.39, 7.44,
     +         7.00, 6.91, 6.21, 6.37, 6.39,
     +         6.60, 7.23, 7.07, 6.76, 6.67,
     +         4.44,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.72, 0.96, 0.76, 0.80,
     +         1.32, 1.37, 1.70, 1.33, 1.07,
     +         0.65, 0.59, 0.92, 0.95, 0.20,
     +         0.89,
     +         0.00, 0.30, 0.57, 0.47, 0.75,
     +         0.69, 0.67, 0.69, 0.59, 0.60,
     +         0.53, 0.51, 0.48, 0.00, 0.02,
     +         0.54, 1.95, 2.00, 2.13, 2.90,
     +         0.90,
     +         4.70, 4.30, 3.98, 4.38, 3.65,
     +         3.41, 4.15, 4.24, 2.65, 2.65,
     +         2.65, 3.51, 4.93, 2.27, 3.02,
     +         3.60, 2.23, 2.00, 2.00, 2.00,
     +         2.00/
      data b0 /6.06, 6.06, 6.06, 6.51, 6.26, 
     +         6.33, 5.91, 5.79, 5.86, 5.80,
     +         5.89, 5.75, 5.80, 6.33, 6.12,
     +         5.63, 5.73, 5.56, 5.00, 3.34,
     +         5.86,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.65, 0.93, 0.82, 1.20, 2.86,
     +         0.76,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.00, 0.34, 1.66, 1.82,
     +         2.07, 2.71, 2.82, 2.99, 1.01,
     +         7.95,
     +         4.70, 4.70, 4.70, 5.42, 4.76,
     +         4.79, 5.21, 4.85, 6.09, 6.09,
     +         6.09, 6.70, 4.28, 3.07, 3.56,
     +         2.00, 2.00, 2.00, 2.00, 2.00, 
     +         2.00/
      data c0 /0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.55, 0.56, 0.58, 0.62,
     +         0.00,
     +         0.00, 0.00, 0.00, 0.00, 0.00,
     +         0.00, 0.58, 0.55, 0.56, 0.56,
     +         0.49, 0.58, 0.56, 0.56, 0.32,
     +         0.00, 0.00, 0.57, 0.26, 0.65,
     +         0.26,
     +         0.81, 0.81, 0.81, 0.83, 0.68,
     +         0.70, 0.14, 0.06, 0.36, 0.37,
     +         0.40, 0.49, 0.00, 0.13, 0.06,
     +         0.59, 0.62, 0.47, 0.37, 0.00,
     +         0.70,
     +         0.50, 0.50, 0.50, 0.50, 0.50,
     +         0.50, 0.18, 0.00, 0.35, 0.35,
     +         0.35, 0.35, 0.50, 0.40, 0.40,
     +         0.47, 0.56, 0.00, 0.00, 0.00,
     +         0.00/
      data D0 /2.0, 2.0, 2.0, 2.0, 2.0, 
     +         2.0, 0.7, 0.7, 0.2, 0.2,
     +         0.2, 0.2, 0.2, 1.0, 1.0,
     +         1.0, 1.0, 1.0, 1.0, 1.0,
     +         1.0,
     +         30.0, 30.0, 30.0, 30.0, 30.0,
     +         30.0, 26.0, 26.0, 22.0, 22.0,
     +         22.0, 22.0, 22.0, 10.0, 10.0,
     +         10.0, 10.0, 10.0, 10.0, 10.0,
     +         10.0/
c
c --- check input L-value
c
      if (L.lt.L0(1).or.L.gt.L0(m)) then
         write(6,*) 'Invarid L-value for D&G model :',L
         write(6,*) '   min. L-value :',L0(1)
         write(6,*) '   max. L-value :',L0(m)
         stop
      endif
c
c --- select parameters
c
      is=m-1
      do i=1,m-1
         if (L.ge.L0(i).and.L.lt.L0(i+1)) then
            is = i
         endif
      enddo
c
c --- intepolate paraemters
c
      do i=1,4
         a(i) = (a0(is+1,i)-a0(is,i))/(L0(is+1)-L0(is))
     +        * (L-L0(is)) + a0(is,i)
         b(i) = (b0(is+1,i)-b0(is,i))/(L0(is+1)-L0(is))
     +        * (L-L0(is)) + b0(is,i)
         c(i) = (c0(is+1,i)-c0(is,i))/(L0(is+1)-L0(is))
     +        * (L-L0(is)) + c0(is,i)
      enddo
      do i=1,2
         D(i) = (d0(is+1,i)-d0(is,i))/(L0(is+1)-L0(is))
     +        * (L-L0(is)) + d0(is,i)
      enddo
c
c --- end of sub-routine
c
      return
      end
c
ccc------------------------------------------------------------
ccc
ccc     Get magnetic field data for Devine and Garret model
ccc     from the centered aligned dipole model
ccc
ccc     subroutine dg_get_b(L,pa,be,bc,bm)
ccc     (in)  L : L-value
ccc     (in)  pa: equatorial pitch angle in degree
ccc     (out) be: magnetic field at equator in Gauss
ccc     (out) bc: magnetic field at the foot print in Gauss
ccc     (out) be: magnetic field at the mirror point in Gauss
ccc
ccc------------------------------------------------------------
c
      subroutine dg_get_b(L,pa,be,bc,bm)
c
      implicit real*8 (a-h,o-z)
      real*8 L,pa,be,bc,bm
      real*8 b0,mlat,pi
c
      data b0 /4.225/ ! surface magnertic field intensity (G)
      data pi /3.141592/
c
c --- magnetic field strength at magnetic equator
c
      be = b0/(L**3)
c
c --- magnetic field strength at the foot of the magnetic field
c
      mlat = acos(1.0/sqrt(L))
      bc = (b0/L**3)*sqrt(1.0+3.0*(sin(mlat))**2)/(cos(mlat))**6
c
c --- magnetic field strength at a particle mirror point
c
      bm = be/(sin(pa*pi/180.0))**2
c
      return
      end
c
ccc------------------------------------------------------------
ccc
ccc     Get integral and differential enregy fluxes
ccc        of Jupiter's radiation belt electrons
ccc        from Devine and Garret model
ccc
ccc subroutine dg_get_flux(L,pa,E,id,flux_i,flux_d)
ccc (input)  L : L-value
ccc          pa: Particle pitch angle in degree
ccc          E : Particle energy in MeV
ccc          id: if 0, original D & G model (JGR 1983)
ccc              if 1, modifued model (GRL 2005)
ccc (output) flux_i : integral flux in count/cm^2/sec/str
ccc          flux_d : differential flux in count/cm^2/sec/str/MeV
ccc
ccc------------------------------------------------------------
c
      subroutine dg_get_flux(L,pa,E,id,flux_i,flux_d)
c
      implicit real*8 (a-h,o-z)
      real*8     L,pa,E,flux_i,flux_d
      real*8     be,bc,bm
      integer    id
      real*8     a(4),b(4),c(4),D(2)
      real*8     x,aa(4)
      real*8     f1,f2
c
      data pi /3.1415927d0/
c
c --- get magnetic field data
c
      call dg_get_b (L,pa,be,bc,bm)
c
c --- get D & G parameters
c
      call dg_get_param (L,a,b,c,D)
c
c --- get flux
c
c     equation (6)
      x = log10(bm/be)/log10(bc/be)
c     inside loss cone (Bm>Bc)
      if (x.gt.1d0) then
         flux_i = 0d0
         flux_d = 0d0
         return
      endif
c
c     equation (7)
      do i=1,4
         a1 = 3d0*(c(i)-1d0)**2*x + 3d0*c(i)*(c(i)-1d0)*x**2
     +      + c(i)**2*x**3
         a2 = 3d0-9d0*c(i)+7d0*c(i)**2
         aa(i) = a(i) + (b(i)-a(i))*a1/a2
      enddo
c
c     equation (8)
      flux_i = aa(1) - aa(2)*log10(E)
     +       + (aa(2)-aa(3))/2d0*log10(1.0+(E/D(1))**2)
     +       + (aa(3)-aa(4))/3d0*log10(1.0+(E/D(2))**3)
      flux_i = 10**(flux_i)
c
c     equation (9)
      flux_d = flux_i/E*
     +         (aa(2)+(aa(3)-aa(2))/(1d0+(D(1)/E)**2)
     +               +(aa(4)-aa(3))/(1d0+(D(2)/E)**3))
c
c --- apply modified model
c
      if (id.eq.1) then
         if (L.lt.4d0) then
            f1 = 0.48d0+1.80d0*(sin(pa*pi/180d0)**40)
            flux_i = f1*flux_i
            flux_d = f1*flux_d
            if (L.gt.2d0.and.L.lt.2.3d0) then
               f2 = 0.6d0*(sin(pa*pi/180d0))**(-3)
               flux_i = flux_i+f2*flux_i
               flux_d = flux_d+f2*flux_d
            endif
         endif
      endif
c
c --- return
c
      return
      end
c
ccc------------------------------------------------------------
ccc
ccc     Get omni integral and differential enregy fluxes
ccc        of Jupiter's radiation belt electrons
ccc        from Devine and Garret model
ccc
ccc subroutine dg_get_omni_flux(L,E,id,oflux_i,oflux_d)
ccc (input)  L : L-value
ccc          E : Particle energy in MeV
ccc          id: if 0, original D & G model (JGR 1983)
ccc              if 1, modifued model (GRL 2005)
ccc (output) oflux_i : omni integral flux in count/cm^2/sec
ccc          oflux_d : omni differential flux in count/cm^2/sec/MeV
ccc
ccc------------------------------------------------------------
c
      subroutine dg_get_omni_flux(L,E,id,oflux_i,oflux_d)
c
      implicit  real*8 (a-h,o-z)
      real*8    L,E
      real*8    oflux_i,oflux_d
      integer   id
c
      integer   nstep
      real*8    dpa,pa
      real*8    flux_i,flux_d
c
      data nstep /90/
      data pi /3.1415926/
c
      dpa = 90.0/real(nstep)
c
      oflux_i = 0.0
      oflux_d = 0.0
c
      do i = 0,nstep
         pa = real(i)*dpa
         call dg_get_flux (L,pa,E,id,flux_i,flux_d)
         oflux_i = oflux_i + flux_i*sin(pa*pi/180.0)*dpa*pi/180.0
         oflux_d = oflux_d + flux_d*sin(pa*pi/180.0)*dpa*pi/180.0
      enddo
c
      oflux_i = oflux_i*4.0*pi
      oflux_d = oflux_d*4.0*pi
c
      return
      end
c
ccc------------------------------------------------------------
ccc
ccc     Get phase space density
ccc        of Jupiter's radiation belt electrons
ccc        from Devine and Garret model
ccc
ccc      subroutine dg_get_psd(u,J,L,id,psd)
ccc (input)  u : magnetic moment in MeV/G
ccc          J : second invariant (fixed to zero in current version)
ccc          L : L-value
ccc          id: if 0, original D & G model (JGR 1983)
ccc              if 1, modified model (GRL 2005)
ccc (output) psd : phase space density (u,J,L) in [/(MeV s)^3]
ccc
ccc------------------------------------------------------------
c
      subroutine dg_get_psd(u,J,L,id,psd)
c
      implicit  real*8 (a-h,o-z)
      real*8    u,J,L
      real*8    psd
      integer   id
c
      real*8    pa,E
      real*8    flux_i,flux_d
      real*8    pi,c,me,ee,mc2
c
      data pi /3.1415926/
      data c  /2.99792458e8/
      data me /9.1093897e-31/
      data ee /1.60217733e-19/
c
      pa = 90.0 ! J is fixed to be zero
c
c --- get magnetic field magnitude at the given L
      call dg_get_b(L,pa,be,bc,bm)
c
c --- electron kinetic energy in MeV
      mc2 = me*c**2/ee*1e-6  ! electron rest energy in MeV
      E = -mc2 + sqrt(2.0*mc2*be*u+mc2**2)  ! MeV
c
c --- get directional differential flux
      call dg_get_flux (L,pa,E,id,flux_i,flux_d)
c
c --- calculate phase space density
      fac = (ee*1e6)**2*1e4
      psd = fac*flux_d*c**2/(E*(E+2.0*mc2)*(1e6*ee)**2)
c
      return
      end
c
ccc------------------------------------------------------------
ccc     Calculate electron life time due to synchlotron radiation
ccc
ccc     subroutine life_time_sync(L,E,pa,tau)
ccc     (in)  L  : L-value
ccc           E  : electron energy in MeV
ccc           pa : eletron equatorial pitch angle in degree
ccc                (fixed to be 90.0 in this version)
ccc     (out) tau: electron life time in sec
ccc------------------------------------------------------------
c
      subroutine life_time_sync(L,E,pa,tau)
c
      implicit real*8 (a-h,o-z)
      real*8          L,E,pa,tau
      real*8          c,me,ee,ev
      real*8          B,g,u,u1,u2,dE,E1,E2,psd,psd1,psd2
      real*8          dfdu,hu,kl,mc2
      real*8          diff
c
c !!! Unit is CGS !!!
      data pi /3.1415926/
      data c  /2.99792458d10/   ! cm/s
      data me /9.1093897d-28/   ! g
      data ee /4.8032068d-10/   ! esu
      data ev /1.60217733d-19/  ! eV -> J
c
c --- get magnetic field
      pa = 90.0
      call dg_get_b(L,pa,be,bc,bm)
c
c --- calculate first invariant
      call E2u(E,be,u)
c
c --- get phase space density (d) and calculate delta
      diff = 0.01
      call dg_get_psd(u,0d0,L,0,psd)
      u1 = u*(1.0+diff)
      u2 = u*(1.0-diff)
      call dg_get_psd(u1,0d0,L,0,psd1)
      call dg_get_psd(u2,0d0,L,0,psd2)
      dfdu = (psd2-psd1)/(u2-u1)
      dfdu = dfdu*u/psd
c
c --- calculate H(u) and K(L)
      mc2 = me*c**2       ! erg
      u1 = u*1d6*ev*1d7   ! erg/G
      hu = sqrt(u1) * sqrt(1.0+mc2/(2.0*u1*be))
     +   * (1.5-1.0/(2.0*(2.0*u1*be/mc2+1.0))+dfdu)
      kl = 4.0/3.0*ee**4/(me**3*c**5)*sqrt(2.0/mc2)*be**2.5
c
c --- calculate life time
      tau = -1.0/kl/hu
c
      return
      end
c
ccc------------------------------------------------------------
ccc     Calculate electron life time due to coulomb scattering
ccc     source : de Pater & Goertz, JGR, 95, 39-50, 1990
ccc
ccc     subroutine life_time_cs(L,E,pa,n0,tau)
ccc     (in)  L  : L-value
ccc           E  : electron energy in MeV
ccc           pa : eletron equatorial pitch angle in degree
ccc                (fixed to be 90.0 in this version)
ccc           n0 : collision particle density [/cc] at L=1
ccc     (out) tau: electron life time in sec
ccc------------------------------------------------------------
c
      subroutine life_time_cc(L,E,pa,n0,tau)
c
      implicit real*8 (a-h,o-z)
      real*8          L,E,pa,n0,tau
      real*8          c,me,ee,ev
      real*8          B,g,u,u1,u2,dE,E1,E2,psd,psd1,psd2
      real*8          dfdE
      real*8          diff
      real*8          ne,tau_co
c
c --- get magnetic field
      pa = 90.0
      call dg_get_b(L,pa,be,bc,bm)
c
c --- calculate first invariant
      diff = 0.01
      E1 = E*(1.0+diff)
      E2 = E*(1.0-diff)
      call E2u(E,be,u)
      call E2u(E1,be,u1)
      call E2u(E2,be,u2)
c
c --- get phase space density f and calculate dfdE
      call dg_get_psd(u,0d0,L,0,psd)
      call dg_get_psd(u1,0d0,L,0,psd1)
      call dg_get_psd(u2,0d0,L,0,psd2)
      dfdE = (psd2-psd1)/(E2-E1)
c
c --- calculate life time
      ne = n0*exp(-7.68*(1.0-1.0/L))
      tau_co = 1.3e12/ne
      ft = 1.0/(2.0*tau_co)
     +   * (dfdE*(E+0.5)/(E**0.5*(E+1.0)**0.5) 
     +   -  psd/(4.0*E**1.5/(E+1.0)**1.5))
      tau = -psd / ft   ! [sec]
c
      return
      end
c
ccc------------------------------------------------------------
ccc     Calculate spectrum index of electron phase space density
ccc
ccc     subroutine dg_spec_index(L,E,pa,alpha)
ccc     (in)  L  : L-value
ccc           E  : electron energy in MeV
ccc           pa : eletron equatorial pitch angle in degree
ccc                (fixed to be 90.0 in this version)
ccc     (out) alpha : spectrum index : f(u)=u^(-aplha)
ccc------------------------------------------------------------
c
      subroutine dg_spec_index(L,E,pa,alpha)
c
      implicit real*8 (a-h,o-z)
      real*8          L,E,pa,alpha
      real*8          be,bc,bm,u,u1,psd,psd1,diff
c
c --- get magnetic field
      pa = 90.0
      call dg_get_b(L,pa,be,bc,bm)
c
c --- calculate first invariant
      call E2u(E,be,u)
c
c --- get phase space density (d) and calculate delta
      diff = 0.01
      call dg_get_psd(u,0d0,L,0,psd)
      u1 = u*(1.0+diff)
      call dg_get_psd(u1,0d0,L,0,psd1)
c
c --- calculate spectrum index
      alpha = log(psd/psd1)/log(u1/u)
c
      return
      end
c
ccc------------------------------------------------------------
ccc     Calculate electron life time due to synchlotron radiation
ccc     Hood Version
ccc
ccc     subroutine life_time_sync_hood(L,E,pa,tau)
ccc     (in)  L  : L-value
ccc           E  : electron energy in MeV
ccc           pa : eletron equatorial pitch angle in degree
ccc                (fixed to be 90.0 in this version)
ccc     (out) tau: electron life time in sec
ccc------------------------------------------------------------
c
      subroutine life_time_sync_hood(L,E,pa,tau)
c
      implicit real*8 (a-h,o-z)
      real*8          L,E,pa,tau
      real*8          c,me,ee,ev,pi
      real*8          be,bc,bm
c
      data pi /3.1415926/
c     !! CGS unit
      data c  /2.99792458d10/   ! cm/s
      data me /9.1093897d-28/   ! g
      data ee /4.8032068d-10/   ! esu
      data ev /1.60217733d-19/  ! eV -> J
c
c --- get magnetic field
      pa = 90.0
      call dg_get_b(L,pa,be,bc,bm)
c
c --- calculate life time
      tau = (3d0*me**4*c**7)
     +    / (2d0*ee**4*be**2*(E*1d6*ev/1d-7)*(sin(pa*pi/180d0))**2)
c
      return
      end
c
ccc------------------------------------------------------------
ccc     calculate electron first invariant from kinetic enrgy
ccc     and mangetic field intensity
ccc
ccc     subroutine E2u (E,B,u)
ccc     (in)  E : electron energy in MeV
ccc           B : magnetic field magnitude in Gauss
ccc     (out) u : first invariant in MeV/Gauss
ccc
ccc------------------------------------------------------------
c
      subroutine E2u (E,B,u)
c
      implicit real*8 (a-h,o-z)
      real*8           E,B,u
      real*8           c,me,ee,mc2
c
      data c  /2.99792458e8/
      data me /9.1093897e-31/
      data ee /1.60217733e-19/
c
      mc2 = me*c**2/ee*1e-6  ! electron rest energy (MeV)
      u = E*(E+2.0*mc2)/(2.0*mc2*b)
c
      return
      end
c
ccc------------------------------------------------------------
ccc     calculate electron kinetic enrgy from first invariant
ccc     and mangetic field intensity
ccc
ccc     subroutine u2E (E,B,u)
ccc     (out) E : electron energy in MeV
ccc     (in)  B : magnetic field magnitude in Gauss
ccc           u : first invariant in MeV/Gauss
ccc
ccc------------------------------------------------------------
c
      subroutine u2E (E,B,u)
c
      implicit real*8 (a-h,o-z)
      real*8           E,B,u
      real*8           c,me,ee,mc2
c
      data c  /2.99792458e8/
      data me /9.1093897e-31/
      data ee /1.60217733e-19/
c
      mc2 = me*c**2/ee*1e-6  ! electron rest energy (MeV)
      E = sqrt(2.0*mc2*B*u+mc2**2)-mc2
c
      return
      end
c
ccc------------------------------------------------------------
ccc
ccc     Get differential enregy fluxes
ccc        of Jupiter's radiation belt electrons
ccc        from Levin et al Model
ccc
ccc subroutine lv_get_flux(L,pa,E,flux_d)
ccc (input)  L : L-value
ccc          pa: Particle pitch angle in degree
ccc          E : Particle energy in MeV
ccc (output) flux_d : differential flux (in count/cm^2/sec/str/MeV ?)
ccc
ccc------------------------------------------------------------
c
      subroutine lv_get_flux(L,pa,E,flux_d)
c
      implicit real*8 (a-h,o-z)
      real*8     L,pa,E,flux_d
      real*8     be,bc,bm,pi
      real*8     nea,nee,ne
c
      parameter (n=9)
      real*8     n1(n-1),n2(n-1),AL(n-1),BL(n-1),L0(n)
c
      real*8     M,E0,eps
      real*8     me,c,ee,mc2
c
c     parameters in Table 1
      data n1 /8*1d0/
      data n2 /50d0,46d0,6*40d0/
      data AL /6d0,8.5d0,22d0,44d0,45d0,90d0,125d0,120d0/
      data BL /28d0,14.5d0,10.4d0,25.5d0,35.7d0,130d0,450d0,1160d0/
      data L0 /1.36,1.44,1.78,2.00,2.24,2.48,2.80,3.30,3.90/
c
c     parameters in Eq.(11)
      data E0,eps /5000d0,2.25d0/
c     paramete in Eq.(9)
      data M /4.218/
c
      data pi /3.1415926d0/
      data c  /2.99792458e8/
      data me /9.1093897e-31/
      data ee /1.60217733e-19/
c
c --- select paramter from L-value
c
      is = 0
      do i=1,n-1
         if (L.ge.L0(i).and.L.lt.L0(i+1)) then
            is = i
         endif
      enddo
c
      if (is.eq.0) then
         n1s = 1.0
         n2s = 1.0
         ALs = 0.0
         BLs = 0.0
      else
         n1s = n1(is)
         n2s = n2(is)
         ALs = AL(is)
         BLs = BL(is)
      endif
c
c --- get magnetic field value
c
c     eq.(9)
      be = M/L**3  ! [Gauss]
c
c --- get phase space density
c
c     eq.(10)
      nea = ALs*(sin(pa*pi/180.0))**n1s
     +    + BLs*(sin(pa*pi/180.0))**n2s
c
c     eq.(11)
      nee = E0/(E0+(E/sqrt(be))**(eps+0.75))
c
c     eq.(8)
      ne = nee * nea
c
c --- get differential flux
c
      mc2 = me*c**2   ! Jule
      
      

c
c --- return
c
      return
      end
c
ccc------------------------------------------------------------
ccc     calculate electron velocity from kinetic enrgy
ccc
ccc     subroutine E2v (E,v)
ccc     (in)  E : electron energy in MeV
ccc     (out) v : electron velocity in m/s
ccc
ccc------------------------------------------------------------
c
      subroutine E2v (E,v)
c
      implicit real*8 (a-h,o-z)
      real*8           E,v
      real*8           c,me,ee,mc2
c
      data c  /2.99792458e8/
      data me /9.1093897e-31/
      data ee /1.60217733e-19/
c
      mc2 = me*c**2/ee*1e-6  ! electron rest energy (MeV)
      v2  = c**2*(E**2+2.0*E*mc2)/(E+mc2)**2
      v = sqrt(v2)
c
      return
      end
c
ccc------------------------------------------------------------
 
