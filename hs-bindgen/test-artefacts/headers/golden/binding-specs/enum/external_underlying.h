// The underlying types of these enums come from an external binding
// specification. An enum gets the instances that need the same class of its
// underlying type only if the underlying type has them. Its pattern synonyms
// need 'Eq' and 'Num', and its 'CEnum' instance needs 'Integral', 'Show' and
// 'Read' as well.

// No instances: neither 'CEnum' nor pattern synonyms
typedef int T;
enum E : T { A, B };

// 'Eq' and 'Num': pattern synonyms, but no 'CEnum'
typedef int U;
enum F : U { C, D };

// All instances
typedef int V;
enum G : V { X = 1, Y = 4 };
