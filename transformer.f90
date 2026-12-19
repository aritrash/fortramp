module transformer_mod
    use mna_core,      only: dp, i32, stamp_conductance, stamp_current_source
    use capacitor_mod, only: CAP_TRAP
    implicit none

    private
    public :: transformer_t
    public :: transformer_init
    public :: transformer_init_custom
    public :: transformer_reset
    public :: transformer_core_eval
    public :: transformer_stamp
    public :: transformer_commit
    public :: transformer_flux
    public :: transformer_mag_current

    ! Normalized flux threshold |lambda / lambda_sat| where sinh switches to a
    ! C1 linear tangent line (cosh(6) ~ 201.7 => permeability collapsed ~200x).
    real(dp), parameter :: U_LIN = 6.0_dp

    real(dp), parameter :: R_MIN = 1.0e-3_dp
    real(dp), parameter :: L_MIN = 1.0e-6_dp

    type :: transformer_t
        ! Terminal node indices (0 = ground)
        integer(i32) :: np1 = 0_i32    ! Primary plate 1 (dot end)
        integer(i32) :: nct = 0_i32    ! Primary center tap (B+ feed)
        integer(i32) :: np2 = 0_i32    ! Primary plate 2
        integer(i32) :: ns1 = 0_i32    ! Secondary hot (dot end)
        integer(i32) :: ns2 = 0_i32    ! Secondary return (common / ground)
        integer(i32) :: n_e = 0_i32    ! Auxiliary MNA unknown: e = d(lambda)/dt (V)

        logical :: has_half2 = .false.
        logical :: has_sec   = .false.

        ! Turns ratio and magnetic core parameters (referred to one half-primary)
        real(dp) :: m          = 1.0_dp   ! Ns / Np  (= 2 * sqrt(Z_sec / Z_pp))
        real(dp) :: l_mag      = 5.0_dp   ! Magnetizing inductance per half-primary (H)
        real(dp) :: g_core     = 0.0_dp   ! Parallel core-loss conductance 1 / R_core (S)
        real(dp) :: lambda_sat = 0.0_dp   ! Saturation flux linkage (Wb); <= 0 = linear
        real(dp) :: sinh_lin   = 0.0_dp   ! Precomputed sinh(U_LIN)
        real(dp) :: cosh_lin   = 1.0_dp   ! Precomputed cosh(U_LIN)

        ! Winding DC resistances (Ohms) and leakage inductances (Henrys)
        real(dp) :: r_pri_half = 60.0_dp
        real(dp) :: r_sec      = 0.4_dp
        real(dp) :: l_leak_p   = 0.01_dp
        real(dp) :: l_leak_s   = 8.0e-5_dp

        ! Converged state (updated strictly inside transformer_commit)
        real(dp) :: i1_prev     = 0.0_dp  ! Current np1 -> nct (A)
        real(dp) :: i2_prev     = 0.0_dp  ! Current nct -> np2 (A)
        real(dp) :: is_prev     = 0.0_dp  ! Current ns1 -> ns2 (A)
        real(dp) :: u1_prev     = 0.0_dp  ! Drop across R+L of half 1 (V)
        real(dp) :: u2_prev     = 0.0_dp  ! Drop across R+L of half 2 (V)
        real(dp) :: us_prev     = 0.0_dp  ! Drop across R+L of secondary (V)
        real(dp) :: e_prev      = 0.0_dp  ! Induced half-primary EMF (V)
        real(dp) :: lambda_prev = 0.0_dp  ! Core flux linkage Np * Phi (Wb)
    end type transformer_t

contains

    ! Wire a guitar output transformer using typical approximate OT ratios.
    !   z_pp       : plate-to-plate reflected load impedance (Ohms, e.g. 4000)
    !   z_sec      : speaker tap impedance (Ohms, e.g. 8)
    !   l_pp_h     : total plate-to-plate primary inductance (H, e.g. 20)
    !   lambda_sat : saturation flux linkage per half-primary (Wb; e.g. 0.6-1.2, <=0 linear)
    subroutine transformer_init(tr, np1, nct, np2, ns1, ns2, n_e, &
                                z_pp, z_sec, l_pp_h, lambda_sat)
        type(transformer_t), intent(out) :: tr
        integer(i32),        intent(in)  :: np1, nct, np2, ns1, ns2, n_e
        real(dp),            intent(in)  :: z_pp, z_sec, l_pp_h, lambda_sat

        real(dp) :: zpp_s, zsec_s, lpp_s, m_val
        real(dp) :: r_p, r_s, l_lp, l_ls, r_c

        if (z_pp > 1.0_dp) then
            zpp_s = z_pp
        else
            zpp_s = 4000.0_dp
        end if

        if (z_sec > 0.1_dp) then
            zsec_s = z_sec
        else
            zsec_s = 8.0_dp
        end if

        if (l_pp_h > 1.0e-3_dp) then
            lpp_s = l_pp_h
        else
            lpp_s = 20.0_dp
        end if

        ! Approximate guitar OT parasitics derived from nominal ratings
        m_val = 2.0_dp * sqrt(zsec_s / zpp_s)
        r_p   = 0.015_dp * zpp_s          ! ~60 Ohms per half at 4 kOhm
        r_s   = 0.05_dp  * zsec_s         ! ~0.4 Ohms at 8 Ohms
        l_lp  = 0.0005_dp * lpp_s         ! ~10 mH per half at 20 H
        l_ls  = m_val * m_val * l_lp      ! matched secondary leakage
        r_c   = 8.0_dp * zpp_s            ! ~32 kOhm core-loss eq. per half

        call transformer_init_custom(tr, np1, nct, np2, ns1, ns2, n_e, &
                                     m_val, 0.25_dp * lpp_s, r_p, r_s, &
                                     l_lp, l_ls, r_c, lambda_sat)
    end subroutine transformer_init

    ! Explicit constructor for measured transformer specs or custom core models.
    ! Pass np2 = nct (or < 0) to disable half 2 (2-winding mode).
    ! Pass ns1 = ns2 (or < 0) to disable secondary (choke/inductor mode).
    subroutine transformer_init_custom(tr, np1, nct, np2, ns1, ns2, n_e, &
                                       m, l_mag, r_pri_half, r_sec, &
                                       l_leak_p, l_leak_s, r_core, lambda_sat)
        type(transformer_t), intent(out) :: tr
        integer(i32),        intent(in)  :: np1, nct, np2, ns1, ns2, n_e
        real(dp),            intent(in)  :: m, l_mag, r_pri_half, r_sec
        real(dp),            intent(in)  :: l_leak_p, l_leak_s, r_core, lambda_sat

        tr%np1 = np1
        tr%nct = nct
        tr%np2 = np2
        tr%ns1 = ns1
        tr%ns2 = ns2
        tr%n_e = n_e

        tr%has_half2 = (np2 >= 0_i32 .and. nct >= 0_i32 .and. np2 /= nct)
        tr%has_sec   = (ns1 >= 0_i32 .and. ns2 >= 0_i32 .and. ns1 /= ns2)

        if (m > 0.0_dp) then
            tr%m = m
        else
            tr%m = 1.0_dp
        end if

        if (l_mag > L_MIN) then
            tr%l_mag = l_mag
        else
            tr%l_mag = L_MIN
        end if

        if (r_pri_half > R_MIN) then
            tr%r_pri_half = r_pri_half
        else
            tr%r_pri_half = R_MIN
        end if

        if (r_sec > R_MIN) then
            tr%r_sec = r_sec
        else
            tr%r_sec = R_MIN
        end if

        if (l_leak_p >= 0.0_dp) then
            tr%l_leak_p = l_leak_p
        else
            tr%l_leak_p = 0.0_dp
        end if

        if (l_leak_s >= 0.0_dp) then
            tr%l_leak_s = l_leak_s
        else
            tr%l_leak_s = 0.0_dp
        end if

        if (r_core > R_MIN) then
            tr%g_core = 1.0_dp / r_core
        else
            tr%g_core = 0.0_dp
        end if

        if (lambda_sat > 0.0_dp) then
            tr%lambda_sat = lambda_sat
        else
            tr%lambda_sat = 0.0_dp
        end if

        tr%sinh_lin = sinh(U_LIN)
        tr%cosh_lin = cosh(U_LIN)

        tr%i1_prev     = 0.0_dp
        tr%i2_prev     = 0.0_dp
        tr%is_prev     = 0.0_dp
        tr%u1_prev     = 0.0_dp
        tr%u2_prev     = 0.0_dp
        tr%us_prev     = 0.0_dp
        tr%e_prev      = 0.0_dp
        tr%lambda_prev = 0.0_dp
    end subroutine transformer_init_custom

    ! Evaluate magnetizing current i_mag (A) and incremental slope
    ! s_mag = d(i_mag)/d(lambda) (1/H) for flux linkage lambda (Wb).
    subroutine transformer_core_eval(tr, lambda, i_mag, s_mag)
        type(transformer_t), intent(in)  :: tr
        real(dp),            intent(in)  :: lambda
        real(dp),            intent(out) :: i_mag, s_mag

        real(dp) :: u, u_abs, u2, inv_l, mag_norm, e_u, inv_e, sh_u, ch_u

        inv_l = 1.0_dp / tr%l_mag

        ! Negated check sends lambda_sat <= 0 (or NaN) cleanly to linear core
        if (.not. (tr%lambda_sat > 0.0_dp)) then
            i_mag = lambda * inv_l
            s_mag = inv_l
            return
        end if

        u     = lambda / tr%lambda_sat
        u_abs = abs(u)

        if (u_abs <= U_LIN) then
            if (u_abs < 1.0e-2_dp) then
                u2   = u * u
                sh_u = u * (1.0_dp + u2 * (1.0_dp / 6.0_dp + u2 * (1.0_dp / 120.0_dp)))
                ch_u = 1.0_dp + u2 * (0.5_dp + u2 * (1.0_dp / 24.0_dp))
            else
                e_u   = exp(u)
                inv_e = 1.0_dp / e_u
                sh_u  = 0.5_dp * (e_u - inv_e)
                ch_u  = 0.5_dp * (e_u + inv_e)
            end if
            i_mag = tr%lambda_sat * inv_l * sh_u
            s_mag = inv_l * ch_u
        else
            ! Odd-symmetric C1 tangent continuation beyond |u| = U_LIN
            mag_norm = tr%sinh_lin + tr%cosh_lin * (u_abs - U_LIN)
            i_mag    = sign(tr%lambda_sat * inv_l * mag_norm, u)
            s_mag    = inv_l * tr%cosh_lin
        end if
    end subroutine transformer_core_eval

    ! Preload winding currents and equilibrium DC core flux after a DC bias solve.
    ! Mismatched push-pull quiescent currents automatically seed DC bias flux.
    subroutine transformer_reset(tr, v_sol, n)
        type(transformer_t), intent(inout) :: tr
        integer(i32),        intent(in)    :: n
        real(dp),            intent(in)    :: v_sol(n)

        real(dp) :: vp1, vct, vp2, vs1, vs2, i_mag_dc, y, y_abs, u_abs

        vp1 = 0.0_dp
        vct = 0.0_dp
        vp2 = 0.0_dp
        vs1 = 0.0_dp
        vs2 = 0.0_dp
        if (tr%np1 > 0_i32) vp1 = v_sol(tr%np1)
        if (tr%nct > 0_i32) vct = v_sol(tr%nct)
        if (tr%np2 > 0_i32) vp2 = v_sol(tr%np2)
        if (tr%ns1 > 0_i32) vs1 = v_sol(tr%ns1)
        if (tr%ns2 > 0_i32) vs2 = v_sol(tr%ns2)

        tr%u1_prev = vp1 - vct
        tr%i1_prev = tr%u1_prev / tr%r_pri_half

        if (tr%has_half2) then
            tr%u2_prev = vct - vp2
            tr%i2_prev = tr%u2_prev / tr%r_pri_half
        else
            tr%u2_prev = 0.0_dp
            tr%i2_prev = 0.0_dp
        end if

        if (tr%has_sec) then
            tr%us_prev = vs1 - vs2
            tr%is_prev = tr%us_prev / tr%r_sec
        else
            tr%us_prev = 0.0_dp
            tr%is_prev = 0.0_dp
        end if

        tr%e_prev = 0.0_dp
        i_mag_dc  = tr%i1_prev + tr%i2_prev + tr%m * tr%is_prev

        if (.not. (tr%lambda_sat > 0.0_dp)) then
            tr%lambda_prev = i_mag_dc * tr%l_mag
        else
            y     = i_mag_dc * tr%l_mag / tr%lambda_sat
            y_abs = abs(y)
            if (y_abs <= tr%sinh_lin) then
                ! Exact inverse asinh(y) without extra cancellation
                u_abs = log(y_abs + sqrt(y_abs * y_abs + 1.0_dp))
            else
                u_abs = U_LIN + (y_abs - tr%sinh_lin) / tr%cosh_lin
            end if
            tr%lambda_prev = sign(tr%lambda_sat * u_abs, y)
        end if
    end subroutine transformer_reset

    ! Internal helper: companion conductance g_w and history current j_w
    ! for a series R_w + L_w winding branch.
    subroutine winding_coeffs(r_w, l_w, u_prev, i_prev, dt, mode, g_w, j_w)
        real(dp),     intent(in)  :: r_w, l_w, u_prev, i_prev, dt
        integer(i32), intent(in)  :: mode
        real(dp),     intent(out) :: g_w, j_w

        real(dp) :: xl

        if (mode == CAP_TRAP) then
            xl  = (2.0_dp * l_w) / dt
            g_w = 1.0_dp / (r_w + xl)
            j_w = g_w * (u_prev + (xl - r_w) * i_prev)
        else
            xl  = l_w / dt
            g_w = 1.0_dp / (r_w + xl)
            j_w = g_w * (xl * i_prev)
        end if
    end subroutine winding_coeffs

    ! Internal helper: stamp one winding (na -> nb) coupled to auxiliary unknown n_e
    ! with turns factor k_w. Preserves exact symmetry across na, nb, and n_e.
    subroutine stamp_winding(G, rhs, n, na, nb, n_e, k_w, g_w, j_w)
        integer(i32), intent(in)    :: n, na, nb, n_e
        real(dp),     intent(inout) :: G(n, n)
        real(dp),     intent(inout) :: rhs(n)
        real(dp),     intent(in)    :: k_w, g_w, j_w

        real(dp) :: kg

        call stamp_conductance(G, n, na, nb, g_w)

        kg = k_w * g_w
        if (na > 0_i32) then
            G(na,  n_e) = G(na,  n_e) - kg
            G(n_e, na)  = G(n_e, na)  - kg
        end if
        if (nb > 0_i32) then
            G(nb,  n_e) = G(nb,  n_e) + kg
            G(n_e, nb)  = G(n_e, nb)  + kg
        end if

        G(n_e, n_e) = G(n_e, n_e) + k_w * kg

        ! Winding history current j_w leaves na and enters nb; contributes +k_w*j_w to n_e
        call stamp_current_source(rhs, n, na, nb, j_w)
        rhs(n_e) = rhs(n_e) + k_w * j_w
    end subroutine stamp_winding

    ! Stamp the transformer into G and rhs for one NR iteration.
    ! At DC (dt <= 0), windings reduce to pure DC resistances and e is pinned to 0 V.
    subroutine transformer_stamp(tr, G, rhs, n, v_guess, dt, mode)
        type(transformer_t), intent(in)    :: tr
        integer(i32),        intent(in)    :: n, mode
        real(dp),            intent(inout) :: G(n, n)
        real(dp),            intent(inout) :: rhs(n)
        real(dp),            intent(in)    :: v_guess(n)
        real(dp),            intent(in)    :: dt

        real(dp) :: g_w, j_w, alpha_t, e_now, lam_base, lam_now
        real(dp) :: i_mag, s_mag, i_m_eq

        if (tr%n_e <= 0_i32) return

        ! DC operating point: inductors are shorts, e = d(lambda)/dt = 0
        if (.not. (dt > 0.0_dp)) then
            call stamp_conductance(G, n, tr%np1, tr%nct, 1.0_dp / tr%r_pri_half)
            if (tr%has_half2) then
                call stamp_conductance(G, n, tr%nct, tr%np2, 1.0_dp / tr%r_pri_half)
            end if
            if (tr%has_sec) then
                call stamp_conductance(G, n, tr%ns1, tr%ns2, 1.0_dp / tr%r_sec)
            end if
            G(tr%n_e, tr%n_e) = G(tr%n_e, tr%n_e) + 1.0_dp
            return
        end if

        ! Transient step: stamp active windings coupled to auxiliary EMF e
        call winding_coeffs(tr%r_pri_half, tr%l_leak_p, tr%u1_prev, tr%i1_prev, &
                            dt, mode, g_w, j_w)
        call stamp_winding(G, rhs, n, tr%np1, tr%nct, tr%n_e, 1.0_dp, g_w, j_w)

        if (tr%has_half2) then
            call winding_coeffs(tr%r_pri_half, tr%l_leak_p, tr%u2_prev, tr%i2_prev, &
                                dt, mode, g_w, j_w)
            call stamp_winding(G, rhs, n, tr%nct, tr%np2, tr%n_e, 1.0_dp, g_w, j_w)
        end if

        if (tr%has_sec) then
            call winding_coeffs(tr%r_sec, tr%l_leak_s, tr%us_prev, tr%is_prev, &
                                dt, mode, g_w, j_w)
            call stamp_winding(G, rhs, n, tr%ns1, tr%ns2, tr%n_e, tr%m, g_w, j_w)
        end if

        ! Core flux-linkage integration & linearized saturating magnetizing branch
        if (mode == CAP_TRAP) then
            alpha_t  = 0.5_dp * dt
            lam_base = tr%lambda_prev + alpha_t * tr%e_prev
        else
            alpha_t  = dt
            lam_base = tr%lambda_prev
        end if

        e_now   = v_guess(tr%n_e)
        lam_now = lam_base + alpha_t * e_now
        call transformer_core_eval(tr, lam_now, i_mag, s_mag)

        ! i_mag(lam) ~ (s_mag * alpha_t) * e - i_m_eq
        i_m_eq            = s_mag * alpha_t * e_now - i_mag
        G(tr%n_e, tr%n_e) = G(tr%n_e, tr%n_e) + tr%g_core + s_mag * alpha_t
        rhs(tr%n_e)       = rhs(tr%n_e) + i_m_eq
    end subroutine transformer_stamp

    ! Commit winding currents, drops, and core flux ONCE after NR converges.
    subroutine transformer_commit(tr, v_sol, n, dt, mode)
        type(transformer_t), intent(inout) :: tr
        integer(i32),        intent(in)    :: n, mode
        real(dp),            intent(in)    :: v_sol(n)
        real(dp),            intent(in)    :: dt

        real(dp) :: vp1, vct, vp2, vs1, vs2, e_now
        real(dp) :: g_w, j_w, u_now

        if (tr%n_e <= 0_i32 .or. .not. (dt > 0.0_dp)) return

        vp1 = 0.0_dp
        vct = 0.0_dp
        vp2 = 0.0_dp
        vs1 = 0.0_dp
        vs2 = 0.0_dp
        if (tr%np1 > 0_i32) vp1 = v_sol(tr%np1)
        if (tr%nct > 0_i32) vct = v_sol(tr%nct)
        if (tr%np2 > 0_i32) vp2 = v_sol(tr%np2)
        if (tr%ns1 > 0_i32) vs1 = v_sol(tr%ns1)
        if (tr%ns2 > 0_i32) vs2 = v_sol(tr%ns2)
        e_now = v_sol(tr%n_e)

        ! Winding 1 (np1 -> nct)
        call winding_coeffs(tr%r_pri_half, tr%l_leak_p, tr%u1_prev, tr%i1_prev, &
                            dt, mode, g_w, j_w)
        u_now      = (vp1 - vct) - e_now
        tr%i1_prev = g_w * u_now + j_w
        tr%u1_prev = u_now

        ! Winding 2 (nct -> np2)
        if (tr%has_half2) then
            call winding_coeffs(tr%r_pri_half, tr%l_leak_p, tr%u2_prev, tr%i2_prev, &
                                dt, mode, g_w, j_w)
            u_now      = (vct - vp2) - e_now
            tr%i2_prev = g_w * u_now + j_w
            tr%u2_prev = u_now
        end if

        ! Secondary (ns1 -> ns2)
        if (tr%has_sec) then
            call winding_coeffs(tr%r_sec, tr%l_leak_s, tr%us_prev, tr%is_prev, &
                                dt, mode, g_w, j_w)
            u_now      = (vs1 - vs2) - tr%m * e_now
            tr%is_prev = g_w * u_now + j_w
            tr%us_prev = u_now
        end if

        ! Advance core flux linkage lambda
        if (mode == CAP_TRAP) then
            tr%lambda_prev = tr%lambda_prev + 0.5_dp * dt * (e_now + tr%e_prev)
        else
            tr%lambda_prev = tr%lambda_prev + dt * e_now
        end if
        tr%e_prev = e_now
    end subroutine transformer_commit

    ! Return last converged core flux linkage (Wb, referred to one half-primary).
    function transformer_flux(tr) result(lambda_wb)
        type(transformer_t), intent(in) :: tr
        real(dp) :: lambda_wb

        lambda_wb = tr%lambda_prev
    end function transformer_flux

    ! Return last converged magnetizing current (A, referred to one half-primary).
    function transformer_mag_current(tr) result(i_mag)
        type(transformer_t), intent(in) :: tr
        real(dp) :: i_mag, s_unused

        call transformer_core_eval(tr, tr%lambda_prev, i_mag, s_unused)
    end function transformer_mag_current

end module transformer_mod
