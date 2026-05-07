c
c plot 2-d emissivity map of Jupiter's synchrotron radiation
c
c-------------------------------------------------------------
c
      include 'jsr_sub.f'
      include 'dg_sub.f'
c
      implicit double precision (a-h,o-z)
      character cfreq*4,cm*1,ct*1,fl*32
c
      data rj /71492d3/   ! 1 Jovian radii (m)
      data au /1.496d11/  ! 1 A.U. [m]
      data ro /4.04d0/    ! observer-Jupiter distance [AU]
c
      yl = 10.0d0   ! radial distance range [RJ]
      zl = 5.0d0    ! vertical distance range [RJ]
      dr = 0.05d0   ! spatial resolution in RJ
      e1 = 1.0d0    ! start energy in MeV
      e2 = 50.0d0   ! stop energy in MeV
      de = 0.1d0    ! energy step in MeV
c
      n_y = int(yl/dr)
      n_z = int(zl/dr)
      n_e = int((e2-e1)/de)+1
      write(6,*) n_y, n_z, n_e
c
      if (iargc().ne.3) then
         write(6,*) 'usage : em_2d_map FFFF I T'
         write(6,*) '   FFFF : frequency in MHz (i4)'
         write(6,*) '   I : 0 - for normal D&G model, 1 - for G+2005'
         write(6,*) '   T : j - JSR only, t - JSR + thermal emission'
         stop
      endif
      call getarg (1,cfreq)
      call getarg (2,cm)
      call getarg (3,ct)
      read(cfreq,*) f
      read(cm,*) icm
      if (cm.eq.'0') then
         fl = '../data/em_2d_map_'//ct//'_'//cfreq//'.out'
      else
         fl = '../data/em_2d_map_'//ct//'_'//cm//'_'//cfreq//'.out'
      endif
c
      open (10,file=fl,status='unknown')
      write(10,*) '# output from em_2d_map.f'
      write(10,*) '# energy range in MeV: min,max,step',e1,e2,de
      write(10,*) '# spatial range in Rj: xy,z,step',yl,zl,dr
      write(10,*) '# y z [W/(m^2 Hz)]'
c
      em_total = 0d0  ! total flux
c
      do i_y = 0,n_y
         y = real(i_y)*dr
         do i_z = 0,n_z
            z = real(i_z)*dr
            ryz = sqrt(y**2+z**2)
            em_spot = 0d0
            if (ryz.le.1d0) then
               if (ct.eq.'t') then ! Add thermal
                  t_total = 10**(1.6532*log10(f)-5.266)
                  em_spot = em_splot + dr**2/3.14*t_total
               endif
            endif
            do i_x = -n_y,n_y
               x = real(i_x)*dr
               rr = sqrt(x**2+y**2+z**2)
               if (rr.le.1d0) goto 200    ! inside the planet
               if (ryz.le.1d0.and.x.lt.0d0) goto 200 ! shadow of the plaent
               do i_e=1,n_e
                  e = e1 + real(i_e-1)*de
c                  call get_em_dg0 (x,y,z,f,e,icm,em)  ! [W/(Hz m^3 MeV)]
                  call get_em_dg (x,y,z,f,e,icm,em)  ! [W/(Hz m^3 MeV)]
                  em = em * de                   ! [W/(Hz m^3)]
                  em = em * (rj*dr)**3           ! [W/Hz]
                  em = em / (ro*au)**2           ! [W/(m^2 Hz)]
                  em_total = em_total + em
                  em_spot = em_spot + em
               enddo
 200           continue
            enddo
            write(10,100) y,z,em_spot
            write(6,100) y,z,em_spot
 100        format (2(f6.2,1x),1pe12.4e3)
         enddo
         write(10,*)
      enddo
c
      write(10,*) '# Total intensity [W/(m^2 Hz)]:',em_total*4
      close (10)
c
      stop
      end
