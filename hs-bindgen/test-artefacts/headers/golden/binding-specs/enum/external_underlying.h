// The underlying type of 'E' comes from an external binding specification that
// gives it no instances, so 'E' derives none of 'Eq', 'Ord', 'Bitfield' and
// 'HasFFIType'. The bindings cannot compile: 'CEnum' needs 'Integral T'.
typedef int T;
enum E : T { A, B };
