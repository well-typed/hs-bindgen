// The underlying types of these enums come from an external binding
// specification. An enum gets the instances that need the same class of its
// underlying type only if the underlying type has them. Its pattern synonyms
// need 'Eq' and 'Num', and its 'CEnum' instance needs 'Integral', 'Show' and
// 'Read' as well. Without 'CEnum', 'Show' and 'Read' show the newtype
// constructor applied to the value.

// No instances: neither 'CEnum' nor pattern synonyms
typedef int T;
enum E : T { A, B };

// 'Eq' and 'Num': pattern synonyms, but no 'CEnum'
typedef int U;
enum F : U { C, D };

// All instances
typedef int V;
enum G : V { X = 1, Y = 4 };

// 'Eq', 'Num', 'Show' and 'Read': pattern synonyms, 'Show' and 'Read', but no
// 'CEnum'
typedef int W;
enum H : W { P = 1, Q = 4 };

// The constants of an untagged enum need 'Eq' and 'Num' of its underlying
// type: we fail 'K' and 'L', but not 'R' and 'S'
enum : T { K, L };
enum : U { R, S };
