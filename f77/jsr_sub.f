ccc
ccc subroutines for calculating JSR
ccc
ccc====================================================
ccc----------------------------------------------------
ccc subroutine p1(b,e,f,pow)
ccc
ccc subroutine to calculate synchrotron radiation power
ccc from an electron
ccc (in)  b   : magnetic field magnitude [Gauss]
ccc       e   : electron energy [MeV]
ccc       f   : emission frequency [MHz]
ccc (out) pow : emission power [W/Hz]
ccc
ccc----------------------------------------------------
      subroutine p1(b,e,f,pow)
c
      implicit double precision (a-h,o-z)
c
      data pi /3.1415926d0/
c
c --- find critical frequency    
      fc = 16.08*b*e**2  ! [MHz]
c
c --- calculate modified bessel's function
      x = f/fc
      ff = sqrt(pi/2.0*x)
     +   * (exp(-x)+3.0/5.0*exp(-1.5*x)+4.0/5.0*exp(-4.5*x))
     +   + 1.21*x**(1.0/3.0)*10.0**(-10.4*x)
c
c --- find emission power
      pow = 2.34e-29*b*ff
c
      return
      end
c
ccc----------------------------------------------
ccc      subroutine get_em(vl,f,e,em)
ccc      In this verstion, position is limitted to be magnetic equator
ccc
ccc (in)  vl : l-value
ccc       f  : JSR frequency [MHz]
ccc       e  : electron energy [MeV]
ccc (out) em : emissivity (using ne=flux/v) [W/(Hz m^3 MeV str)]
ccc----------------------------------------------
c
      subroutine get_em(vl,f,e,em)
c
      implicit double precision (a-h,o-z)
c
c --- find magnetic field
c
      call dg_get_b(vl,90.0d0,be,bc,bm)  ! be:equatorial magnetic field [Gauss]
c
c --- find phase space density
c
      call dg_get_flux(vl,90.d0,e,0,flux_i,flux_d) ! differential flux
c
c --- find electron velocity
c
      call E2v(e,v)
c
c --- find JSR emissivity
c
      call p1(be,e,f,pow) ! emission power from an electron
      em = pow*flux_d/(v*1d2)*1d6  ![W/(Hz m^3 MeV str)]
c
      return
      end
c
ccc----------------------------------------------
ccc      subroutine get_em_dg(x,y,z,f,e,im,em)
ccc
ccc (in)  x,y,z : position (unit of RJ)
ccc       f  : JSR frequency [MHz]
ccc       e  : electron energy [MeV]
ccc       im : particle model: 0 for normal D&G, 1 for modified one
ccc (out) em : emissivity (using ne=flux/v) [W/(Hz m^3 MeV)]
ccc----------------------------------------------
c
      subroutine get_em_dg(x,y,z,f,e,im,em)
c
      implicit double precision (a-h,o-z)
c
      data pi /3.1415927/
c
c --- find polar coordinate
c
      call xyz2rtp(x,y,z,r,t,p,vl)
c
c     limit of DG model
      if (vl.lt.1.089.or.vl.gt.30.0) then
         em = 0.0
         return
      elseif (vl.gt.16.0) then
         vl0 = 16.0
      else
         vl0 = vl
      endif
cc     limit of DG model
c      if (vl.lt.1.089.or.vl.gt.16.0) then
c         em = 0.0
c         return
c      endif
c
c --- find magnetic field
c
      call dipole_j(r,t,p,br,bt,bp)
      bb = sqrt(br**2+bt**2+bp**2)
      call dipole_j(vl,90d0,p,br_eq,bt_eq,bp_eq)
      bb_eq = sqrt(br_eq**2+bt_eq**2+bp_eq**2)
c
c --- find pitch angle
c
      call pitch_ang(r,t,p,pang)
c
c --- find equatorial pitch angle
c
      pang_eq = asin(sqrt(bb_eq/bb)*sin(pang*pi/180.0))*180.0/pi
c      write(80,*) x,y,z,bb,bb_eq
c      write(90,*) x,y,z,pang,pang_eq
c
c --- find phase space density
c
      call dg_get_flux(vl0,pang_eq,e,im,flux_i,flux_d) ! differential flux
c      write(70,*) x,y,z,flux_d
c
c --- find electron velocity
c
      call E2v(e,v)
c
c --- find JSR flux
c
      call p1(bb,e,f,pow) ! emission power from an electron
c     assume same electron flux within the emission beam width
      em = pow*flux_d/(v*1d2)*1d6  ![W/(Hz m^3 MeV)]
c
**      em = em*bb/bb_eq
      if (vl.gt.10.0.and.vl.lt.30.0) em = em*10.0
c
      return
      end
c
ccc----------------------------------------------------
ccc subroutine xyz2rtp(x,y,z,r,t,p,vl)
ccc Convert coordinate system (x,y,z) to (L,thita,phi)
ccc In this version, centerd aligned dipole is adapted.
ccc Jupiter-observer direction is parallel to the dipole equator
ccc
ccc (in)
ccc x (RJ): jupiter to the earth (observer)
ccc y (RJ): dipole axis cross x (positive duskward in this case)
ccc z (RJ): x cross y (parallel to the dipole axis and positive northward)
ccc
ccc (out)
ccc r (RJ): radial distance from Jupiter
ccc thita (deg) : magnetic co-latitude
ccc phi   (deg) : longitude from x-axis.
ccc vl    : L-value (if vl=-1, invalid input (x=y=0))
ccc
ccc----------------------------------------------------
c
      subroutine xyz2rtp(x,y,z,r,t,p,vl)
c
      implicit double precision (a-h,o-z)
c
      data rj /71398.0/  ! km
      data pi /3.1415927/
c
      r = sqrt(x**2+y**2+z**2)
      rxy = sqrt(x**2+y**2)
c
      if (z.eq.0.0) then
         t = 90.0
      else
         t = atan(rxy/z)*180.0/pi
         if (t.lt.0.0) t = 180.0+t
      endif
c
      if (x.eq.0.0) then
         if (y.ge.0.0) then
            p = 90.0
         elseif (y.lt.0.0) then
            p = -90.0
         endif
      else
         p = atan2(y,x)*180.0/pi
      endif
c
      if (t.eq.0.0) then
         vl = -1.0
      else
         vl = r/(sin(t*pi/180.0))**2
      endif
c
      return
      end
c
ccc----------------------------------------------------
ccc subroutine dipole_j(r,t,p,br,bt,bp)
ccc Find magnetic field vector of Jupiter
ccc In this verstion, magnetic field model is centered aligned dipole
ccc whose magnetic moment is 4.278 gauss rj^3
ccc
ccc (in)
ccc t     (Rj)  : distance from Jupiter center (Rj)
ccc thita (deg) : magnetic co-latitude
ccc phi   (deg) : magnetic longitude (system III longitude)
ccc (out)
ccc br (G)     : magnetic field vector (r-comp)
ccc bt (G)     : magnetic field vector (theta-comp)
ccc bp (G)     : magnetic field vector (phi-comp)
ccc
ccc----------------------------------------------------
c
      subroutine dipole_j(r,t,p,br,bt,bp)
c
      implicit double precision (a-h,o-z)
      double precision mj   ! magnetic moment of Jupiter dipole field
c
      data mj /4.278/       ! O4 model
      data rj /71398.0/     ! jovian radii (km)
      data pi /3.1415927/
c
      br = -mj*r**(-3)*2.0*cos(t*pi/180.0)
      bt = -mj*r**(-3)*sin(t*pi/180.0)
      bp = 0.0
c
      return
      end
c
ccc----------------------------------------------------
ccc subroutine pitch_ang(r,t,p,pang)
ccc Find pitch angle between observer (x,0,0)
ccc      and magnetic field vector at (r,t,p)
ccc
ccc (in)
ccc t     (Rj)  : distance from Jupiter center (Rj)
ccc thita (deg) : magnetic co-latitude
ccc phi   (deg) : magnetic longitude (system III longitude)
ccc (out)
ccc pang        : pitch angle [deg]
ccc
ccc----------------------------------------------------
c
      subroutine pitch_ang(r,t,p,pang)
c
      implicit double precision (a-h,o-z)
c
      data pi /3.1415927/
c
c --- find magnetic field vector at (r,t,p)
c
      call dipole_j(r,t,p,br,bt,bp)
      bb = sqrt(br**2+bt**2+bp**2)
c      write(6,*) 'MAG ',real(br/bb),real(bt/bb),real(bp/bb)
c
c --- find vector from jupiter to observer in the rtp coordinate
c
      or = sin(t*pi/180.0)*cos(p*pi/180.0)
      ot = cos(t*pi/180.0)*cos(p*pi/180.0)
      op = -sin(p*pi/180.0)
c
c      write(6,*) 'OBS',real(or),real(ot),real(op)
c
c --- find pitch angle
c
      ob = or*br+ot*bt+op*bp
      bb = sqrt(br**2+bt**2+bp**2)
      pang = acos(ob/bb)*180.0/pi
c
      return
      end


