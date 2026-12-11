! Every operator and function, applied to operands a and b whose derivatives
! are the reference jets ja and jb. Included once per order by
! av_utest_orders.f90, which declares a, b and w at that order.

    ! --- addition
    w = a + n ;  call chk('d + i', w, ja + e0*n)
    w = a + c ;  call chk('d + r', w, ja + e0*c)
    w = n + a ;  call chk('i + d', w, ja + e0*n)
    w = c + a ;  call chk('r + d', w, ja + e0*c)
    w = a + b ;  call chk('d + d', w, ja + jb)

    ! --- subtraction and negation
    w = a - n ;  call chk('d - i', w, ja - e0*n)
    w = a - c ;  call chk('d - r', w, ja - e0*c)
    w = n - a ;  call chk('i - d', w, e0*n - ja)
    w = c - a ;  call chk('r - d', w, e0*c - ja)
    w = a - b ;  call chk('d - d', w, ja - jb)
    w = -a    ;  call chk('-d',    w, -ja)

    ! --- multiplication
    w = a * n ;  call chk('d * i', w, ja*n)
    w = a * c ;  call chk('d * r', w, ja*c)
    w = n * a ;  call chk('i * d', w, ja*n)
    w = c * a ;  call chk('r * d', w, ja*c)
    w = a * b ;  call chk('d * d', w, jmul(ja, jb))

    ! --- division
    w = a / n ;  call chk('d / i', w, ja/n)
    w = a / c ;  call chk('d / r', w, ja/c)
    w = n / a ;  call chk('i / d', w, n*jcomp(f_pow(ja(0), -1.0d0), ja))
    w = c / a ;  call chk('r / d', w, c*jcomp(f_pow(ja(0), -1.0d0), ja))
    w = a / b ;  call chk('d / d', w, jmul(ja, jcomp(f_pow(jb(0), -1.0d0), jb)))

    ! --- powers
    w = a ** n    ;  call chk('d ** i',      w, jcomp(f_pow(ja(0), real(n,8)), ja))
    w = a ** (-2) ;  call chk('d ** (-2)',   w, jcomp(f_pow(ja(0), -2.0d0), ja))
    w = a ** 0    ;  call chk('d ** 0',      w, e0)
    w = a ** 1    ;  call chk('d ** 1',      w, ja)
    w = a ** c    ;  call chk('d ** r',      w, jcomp(f_pow(ja(0), c), ja))
    w = n ** a    ;  call chk('i ** d',      w, jcomp(f_expb(real(n,8), ja(0)), ja))
    w = c ** a    ;  call chk('r ** d',      w, jcomp(f_expb(c, ja(0)), ja))
    w = a ** b    ;  call chk('d ** d',      w, jpow(ja, jb))

    ! --- functions
    w = sin(a)   ;  call chk('sin(d)',   w, jcomp(f_sin(ja(0)),   ja))
    w = cos(a)   ;  call chk('cos(d)',   w, jcomp(f_cos(ja(0)),   ja))
    w = tan(a)   ;  call chk('tan(d)',   w, jcomp(f_tan(ja(0)),   ja))
    w = sinh(a)  ;  call chk('sinh(d)',  w, jcomp(f_sinh(ja(0)),  ja))
    w = cosh(a)  ;  call chk('cosh(d)',  w, jcomp(f_cosh(ja(0)),  ja))
    w = tanh(a)  ;  call chk('tanh(d)',  w, jcomp(f_tanh(ja(0)),  ja))
    w = sqrt(a)  ;  call chk('sqrt(d)',  w, jcomp(f_pow(ja(0), 0.5d0), ja))
    w = exp(a)   ;  call chk('exp(d)',   w, jcomp(f_expb(exp(1.0d0), ja(0)), ja))
    w = log(a)   ;  call chk('log(d)',   w, jcomp(f_log(ja(0)),   ja))
    w = log10(a) ;  call chk('log10(d)', w, jcomp(f_log(ja(0)),   ja)/log(10.0d0))

    ! --- inverse trigonometric functions (asin and acos need |x| < 1: b)
    w = asin(b)  ;  call chk('asin(d)',  w, jcomp(f_asin(jb(0)), jb))
    w = acos(b)  ;  call chk('acos(d)',  w, (acos(jb(0)) + asin(jb(0)))*e0 - jcomp(f_asin(jb(0)), jb))
    w = atan(a)  ;  call chk('atan(d)',  w, jcomp(f_atan(ja(0)), ja))

    ! --- atan2 in each quadrant, either argument the larger, and with reals
    w = atan2(a, b)   ;  call chk('atan2(d, d) |y| > |x|', w, jatan2(ja, jb))
    w = atan2(b, a)   ;  call chk('atan2(d, d) |x| > |y|', w, jatan2(jb, ja))
    w = atan2(a, -b)  ;  call chk('atan2(d, d) x < 0',     w, jatan2(ja, -jb))
    w = atan2(-b, -a) ;  call chk('atan2(d, d) x, y < 0',  w, jatan2(-jb, -ja))
    w = atan2(-a, b)  ;  call chk('atan2(d, d) y < 0',     w, jatan2(-ja, jb))
    w = atan2(a, c)   ;  call chk('atan2(d, r)',           w, jatan2(ja, c*e0))
    w = atan2(c, a)   ;  call chk('atan2(r, d)',           w, jatan2(c*e0, ja))
    w = atan2(a, -c)  ;  call chk('atan2(d, r) x < 0',     w, jatan2(ja, -c*e0))

    ! --- abs either side of zero
    w = abs(a)   ;  call chk('abs(d) x > 0', w, ja)
    w = abs(-a)  ;  call chk('abs(d) x < 0', w, ja)
