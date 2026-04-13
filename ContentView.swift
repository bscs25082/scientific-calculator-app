import SwiftUI
import Foundation

// MARK: - Fraction
struct Fraction: Equatable, CustomStringConvertible {
    var numerator: Int
    var denominator: Int

    init(_ numerator: Int = 0, _ denominator: Int = 1) {
        self.numerator = numerator
        self.denominator = denominator == 0 ? 1 : denominator
        simplify()
    }

    mutating func simplify() {
        if denominator == 0 { denominator = 1 }
        let g = Fraction.gcd(abs(numerator), abs(denominator))
        numerator /= max(g, 1)
        denominator /= max(g, 1)
        if denominator < 0 {
            numerator *= -1
            denominator *= -1
        }
    }

    static func gcd(_ a: Int, _ b: Int) -> Int {
        b == 0 ? a : gcd(b, a % b)
    }

    static func + (lhs: Fraction, rhs: Fraction) -> Fraction {
        Fraction(lhs.numerator * rhs.denominator + rhs.numerator * lhs.denominator,
                 lhs.denominator * rhs.denominator)
    }

    static func - (lhs: Fraction, rhs: Fraction) -> Fraction {
        Fraction(lhs.numerator * rhs.denominator - rhs.numerator * lhs.denominator,
                 lhs.denominator * rhs.denominator)
    }

    static func * (lhs: Fraction, rhs: Fraction) -> Fraction {
        Fraction(lhs.numerator * rhs.numerator, lhs.denominator * rhs.denominator)
    }

    static func / (lhs: Fraction, rhs: Fraction) -> Fraction {
        Fraction(lhs.numerator * rhs.denominator, lhs.denominator * rhs.numerator)
    }

    var description: String { "\(numerator) / \(denominator)" }
}

// MARK: - Complex Number
struct ComplexNumber: Equatable, CustomStringConvertible {
    var real: Double
    var imaginary: Double

    init(_ real: Double = 0, _ imaginary: Double = 0) {
        self.real = real
        self.imaginary = imaginary
    }

    static func + (lhs: ComplexNumber, rhs: ComplexNumber) -> ComplexNumber {
        ComplexNumber(lhs.real + rhs.real, lhs.imaginary + rhs.imaginary)
    }

    static func - (lhs: ComplexNumber, rhs: ComplexNumber) -> ComplexNumber {
        ComplexNumber(lhs.real - rhs.real, lhs.imaginary - rhs.imaginary)
    }

    static func * (lhs: ComplexNumber, rhs: ComplexNumber) -> ComplexNumber {
        ComplexNumber(
            lhs.real * rhs.real - lhs.imaginary * rhs.imaginary,
            lhs.real * rhs.imaginary + lhs.imaginary * rhs.real
        )
    }

    var description: String {
        imaginary >= 0 ? "\(real) + \(imaginary)i" : "\(real) - \(abs(imaginary))i"
    }
}

// MARK: - Polynomial
struct PolynomialTerm: Identifiable, Hashable {
    let id = UUID()
    var coefficient: Int
    var power: Int
}

struct Polynomial: Equatable, CustomStringConvertible {
    var terms: [PolynomialTerm] = []

    init(_ terms: [PolynomialTerm] = []) {
        self.terms = terms
        self = simplified()
    }

    func simplified() -> Polynomial {
        var bucket: [Int: Int] = [:]
        for t in terms {
            bucket[t.power, default: 0] += t.coefficient
        }
        let reduced = bucket
            .filter { $0.value != 0 }
            .map { PolynomialTerm(coefficient: $0.value, power: $0.key) }
            .sorted { $0.power > $1.power }
        return Polynomial(unsafeTerms: reduced)
    }

    private init(unsafeTerms: [PolynomialTerm]) {
        self.terms = unsafeTerms
    }

    var degree: Int { terms.map(\ .power).max() ?? -1 }
    var leadingCoefficient: Int {
        guard let top = terms.max(by: { $0.power < $1.power }) else { return 0 }
        return top.coefficient
    }

    static func + (lhs: Polynomial, rhs: Polynomial) -> Polynomial {
        Polynomial(lhs.terms + rhs.terms)
    }

    static func - (lhs: Polynomial, rhs: Polynomial) -> Polynomial {
        Polynomial(lhs.terms + rhs.terms.map { PolynomialTerm(coefficient: -$0.coefficient, power: $0.power) })
    }

    static func * (lhs: Polynomial, rhs: Polynomial) -> Polynomial {
        var result: [PolynomialTerm] = []
        for a in lhs.terms {
            for b in rhs.terms {
                result.append(.init(coefficient: a.coefficient * b.coefficient, power: a.power + b.power))
            }
        }
        return Polynomial(result)
    }

    func evaluate(at x: Int) -> Int {
        var ans = 0
        for t in terms {
            if t.power >= 0 {
                ans += t.coefficient * Int(pow(Double(x), Double(t.power)))
            } else {
                let denom = Int(pow(Double(x), Double(-t.power)))
                if denom != 0 { ans += t.coefficient / denom }
            }
        }
        return ans
    }

    func derivative() -> Polynomial {
        Polynomial(terms.compactMap { t in
            guard t.power != 0 else { return nil }
            return PolynomialTerm(coefficient: t.coefficient * t.power, power: t.power - 1)
        })
    }

    func integration() -> Polynomial {
        Polynomial(terms.compactMap { t in
            let newPower = t.power + 1
            guard newPower != 0, t.coefficient % newPower == 0 else { return nil }
            return PolynomialTerm(coefficient: t.coefficient / newPower, power: newPower)
        })
    }

    func displayIntegration() -> String {
        let sorted = simplified().terms.sorted { $0.power > $1.power }
        guard !sorted.isEmpty else { return "0 + C" }
        var pieces: [String] = []
        for t in sorted {
            let newPower = t.power + 1
            if newPower == 0 {
                let coeff = t.coefficient
                let piece = abs(coeff) == 1 ? "ln|x|" : "\(abs(coeff))ln|x|"
                pieces.append((coeff < 0 && pieces.isEmpty) ? "-\(piece)" : (coeff < 0 ? "- \(piece)" : (pieces.isEmpty ? piece : "+ \(piece)")))
                continue
            }
            let sign = t.coefficient * newPower >= 0 ? 1 : -1
            let num = abs(t.coefficient)
            let den = abs(newPower)
            let g = Fraction.gcd(num, den)
            let rn = num / max(g, 1)
            let rd = den / max(g, 1)
            let coeffText: String
            if rn == 1 && rd == 1 { coeffText = "" }
            else if rd == 1 { coeffText = "\(rn)" }
            else { coeffText = "\(rn)/\(rd)" }

            let termText: String
            if newPower == 1 {
                termText = coeffText + "x"
            } else {
                termText = coeffText + "x^\(newPower)"
            }
            let decorated = sign < 0
                ? (pieces.isEmpty ? "-\(termText)" : "- \(termText)")
                : (pieces.isEmpty ? termText : "+ \(termText)")
            pieces.append(decorated)
        }
        return pieces.joined(separator: " ") + " + C"
    }

    func division(by divisor: Polynomial) -> Polynomial {
        var dividend = self.simplified()
        let divisor = divisor.simplified()
        if divisor.terms.isEmpty || dividend.terms.isEmpty || dividend.degree < divisor.degree { return Polynomial() }
        var result: [PolynomialTerm] = []

        while !dividend.terms.isEmpty && dividend.degree >= divisor.degree {
            let lc1 = dividend.leadingCoefficient
            let lc2 = divisor.leadingCoefficient
            if lc2 == 0 || lc1 % lc2 != 0 { break }
            let coeff = lc1 / lc2
            let power = dividend.degree - divisor.degree
            let q = Polynomial([.init(coefficient: coeff, power: power)])
            result.append(.init(coefficient: coeff, power: power))
            dividend = (dividend - (divisor * q)).simplified()
        }
        return Polynomial(result)
    }

    func remainder(by divisor: Polynomial) -> Polynomial {
        var dividend = self.simplified()
        let divisor = divisor.simplified()
        if divisor.terms.isEmpty { return Polynomial() }
        if dividend.terms.isEmpty || dividend.degree < divisor.degree { return dividend }
        while !dividend.terms.isEmpty && dividend.degree >= divisor.degree {
            let lc1 = dividend.leadingCoefficient
            let lc2 = divisor.leadingCoefficient
            if lc2 == 0 || lc1 % lc2 != 0 { break }
            let coeff = lc1 / lc2
            let power = dividend.degree - divisor.degree
            let q = Polynomial([.init(coefficient: coeff, power: power)])
            dividend = (dividend - (divisor * q)).simplified()
        }
        return dividend.simplified()
    }

    static func == (lhs: Polynomial, rhs: Polynomial) -> Bool {
        lhs.simplified().description == rhs.simplified().description
    }

    var description: String {
        let sorted = simplified().terms.sorted { $0.power > $1.power }
        guard !sorted.isEmpty else { return "0" }
        var out = ""
        for (index, t) in sorted.enumerated() {
            if t.coefficient == 0 { continue }
            let sign = t.coefficient < 0 ? "-" : "+"
            let coeff = abs(t.coefficient)
            let prefix: String
            if index == 0 {
                prefix = sign == "-" ? "-" : ""
            } else {
                prefix = sign == "-" ? " - " : " + "
            }

            let body: String
            switch t.power {
            case 0: body = "\(coeff)"
            case 1: body = coeff == 1 ? "x" : "\(coeff)x"
            default: body = coeff == 1 ? "x^\(t.power)" : "\(coeff)x^\(t.power)"
            }
            out += prefix + body
        }
        return out.isEmpty ? "0" : out
    }
}

// MARK: - Set
struct IntSetModel: Equatable, CustomStringConvertible {
    var values: [Int] = []

    init(_ values: [Int] = []) {
        self.values = Array(Set(values)).sorted()
    }

    static func + (lhs: IntSetModel, rhs: IntSetModel) -> IntSetModel {
        IntSetModel(lhs.values + rhs.values)
    }

    static func - (lhs: IntSetModel, rhs: IntSetModel) -> IntSetModel {
        IntSetModel(lhs.values.filter { !rhs.values.contains($0) })
    }

    static func * (lhs: IntSetModel, rhs: IntSetModel) -> IntSetModel {
        IntSetModel(lhs.values.filter { rhs.values.contains($0) })
    }

    static func < (lhs: IntSetModel, rhs: IntSetModel) -> Bool {
        lhs.values.count < rhs.values.count && lhs.values.allSatisfy { rhs.values.contains($0) }
    }

    mutating func prefixIncrement() { values = Array(Set(values.map { $0 + 1 })).sorted() }
    func postfixIncremented() -> (old: IntSetModel, new: IntSetModel) {
        let old = self
        var newer = self
        newer.prefixIncrement()
        return (old, newer)
    }

    var description: String { "{ " + values.map(String.init).joined(separator: " , ") + " }" }
}

// MARK: - Big Integer
struct BigInteger: Equatable, Comparable, CustomStringConvertible {
    private var digits: [Int] // little-endian
    private var isNegative: Bool

    init(_ string: String = "0") {
        let s = string.trimmingCharacters(in: .whitespacesAndNewlines)
        if s.isEmpty { self.digits = [0]; self.isNegative = false; return }
        var sign = false
        var body = s
        if body.first == "-" { sign = true; body.removeFirst() }
        else if body.first == "+" { body.removeFirst() }
        body = String(body.drop { $0 == "0" })
        if body.isEmpty || body.contains(where: { !$0.isNumber }) {
            self.digits = [0]
            self.isNegative = false
            return
        }
        self.digits = body.reversed().compactMap { Int(String($0)) }
        self.isNegative = sign
        normalize()
    }

    init(_ int: Int) { self.init(String(int)) }

    mutating private func normalize() {
        while digits.count > 1 && digits.last == 0 { digits.removeLast() }
        if digits == [0] { isNegative = false }
    }

    private static func compareAbs(_ a: BigInteger, _ b: BigInteger) -> Int {
        if a.digits.count != b.digits.count { return a.digits.count < b.digits.count ? -1 : 1 }
        for i in stride(from: a.digits.count - 1, through: 0, by: -1) {
            if a.digits[i] != b.digits[i] { return a.digits[i] < b.digits[i] ? -1 : 1 }
        }
        return 0
    }

    private static func addAbs(_ a: BigInteger, _ b: BigInteger) -> BigInteger {
        let n = max(a.digits.count, b.digits.count)
        var result: [Int] = []
        var carry = 0
        for i in 0..<n {
            let x = i < a.digits.count ? a.digits[i] : 0
            let y = i < b.digits.count ? b.digits[i] : 0
            let sum = x + y + carry
            result.append(sum % 10)
            carry = sum / 10
        }
        if carry > 0 { result.append(carry) }
        var v = BigInteger()
        v.digits = result
        v.isNegative = false
        v.normalize()
        return v
    }

    private static func subtractAbs(_ a: BigInteger, _ b: BigInteger) -> BigInteger {
        var result: [Int] = []
        var borrow = 0
        for i in 0..<a.digits.count {
            let x = a.digits[i]
            let y = i < b.digits.count ? b.digits[i] : 0
            var diff = x - y - borrow
            if diff < 0 { diff += 10; borrow = 1 } else { borrow = 0 }
            result.append(diff)
        }
        var v = BigInteger()
        v.digits = result
        v.isNegative = false
        v.normalize()
        return v
    }

    static func + (lhs: BigInteger, rhs: BigInteger) -> BigInteger {
        if lhs.isNegative == rhs.isNegative {
            var ans = addAbs(lhs, rhs)
            ans.isNegative = lhs.isNegative
            ans.normalize()
            return ans
        }
        let cmp = compareAbs(lhs, rhs)
        if cmp == 0 { return BigInteger("0") }
        if cmp > 0 {
            var ans = subtractAbs(lhs, rhs)
            ans.isNegative = lhs.isNegative
            ans.normalize()
            return ans
        } else {
            var ans = subtractAbs(rhs, lhs)
            ans.isNegative = rhs.isNegative
            ans.normalize()
            return ans
        }
    }

    static func - (lhs: BigInteger, rhs: BigInteger) -> BigInteger {
        var copy = rhs
        if copy.description != "0" { copy.isNegative.toggle() }
        return lhs + copy
    }

    static func < (lhs: BigInteger, rhs: BigInteger) -> Bool {
        if lhs.isNegative != rhs.isNegative { return lhs.isNegative }
        let cmp = compareAbs(lhs, rhs)
        return lhs.isNegative ? cmp > 0 : cmp < 0
    }

    var description: String {
        let num = digits.reversed().map(String.init).joined()
        return isNegative ? "-\(num)" : num
    }
}

// MARK: - Matrix
struct Matrix: Equatable, CustomStringConvertible {
    var rows: Int
    var columns: Int
    var grid: [[Double]]

    init(rows: Int = 0, columns: Int = 0, fill: Double = 0) {
        self.rows = max(rows, 0)
        self.columns = max(columns, 0)
        self.grid = Array(repeating: Array(repeating: fill, count: max(columns, 0)), count: max(rows, 0))
    }

    subscript(r: Int, c: Int) -> Double {
        get { grid[r][c] }
        set { grid[r][c] = newValue }
    }

    static func + (lhs: Matrix, rhs: Matrix) -> Matrix {
        guard lhs.rows == rhs.rows, lhs.columns == rhs.columns else { return Matrix() }
        var m = lhs
        for r in 0..<lhs.rows {
            for c in 0..<lhs.columns { m[r, c] += rhs[r, c] }
        }
        return m
    }

    static func - (lhs: Matrix, rhs: Matrix) -> Matrix {
        guard lhs.rows == rhs.rows, lhs.columns == rhs.columns else { return Matrix() }
        var m = lhs
        for r in 0..<lhs.rows {
            for c in 0..<lhs.columns { m[r, c] -= rhs[r, c] }
        }
        return m
    }

    static func * (lhs: Matrix, rhs: Matrix) -> Matrix {
        guard lhs.columns == rhs.rows else { return Matrix() }
        var out = Matrix(rows: lhs.rows, columns: rhs.columns)
        for r in 0..<lhs.rows {
            for c in 0..<rhs.columns {
                var s = 0.0
                for k in 0..<lhs.columns { s += lhs[r, k] * rhs[k, c] }
                out[r, c] = s
            }
        }
        return out
    }

    static func * (lhs: Matrix, rhs: Int) -> Matrix {
        var out = lhs
        for r in 0..<lhs.rows { for c in 0..<lhs.columns { out[r, c] *= Double(rhs) } }
        return out
    }

    static func / (lhs: Matrix, rhs: Int) -> Matrix {
        guard rhs != 0 else { return Matrix() }
        var out = lhs
        for r in 0..<lhs.rows { for c in 0..<lhs.columns { out[r, c] /= Double(rhs) } }
        return out
    }

    static prefix func - (value: Matrix) -> Matrix {
        var out = value
        for r in 0..<value.rows { for c in 0..<value.columns { out[r, c] *= -1 } }
        return out
    }

    mutating func preIncrement() { for r in 0..<rows { for c in 0..<columns { grid[r][c] += 1 } } }
    func postIncremented() -> (old: Matrix, new: Matrix) { var n = self; n.preIncrement(); return (self, n) }
    mutating func preDecrement() { for r in 0..<rows { for c in 0..<columns { grid[r][c] -= 1 } } }
    func postDecremented() -> (old: Matrix, new: Matrix) { var n = self; n.preDecrement(); return (self, n) }

    mutating func addRow(_ row: [Double]) {
        guard columns > 0, row.count == columns else { return }
        grid.append(row)
        rows += 1
    }

    mutating func addColumn(_ column: [Double]) {
        guard rows > 0, column.count == rows else { return }
        for r in 0..<rows { grid[r].append(column[r]) }
        columns += 1
    }

    mutating func removeRow(_ index: Int) {
        guard index >= 0, index < rows else { return }
        grid.remove(at: index)
        rows -= 1
        if rows == 0 { columns = 0 }
    }

    mutating func removeColumn(_ index: Int) {
        guard index >= 0, index < columns else { return }
        for r in 0..<rows { grid[r].remove(at: index) }
        columns -= 1
        if columns == 0 { rows = 0; grid = [] }
    }

    func transpose() -> Matrix {
        var out = Matrix(rows: columns, columns: rows)
        for r in 0..<rows { for c in 0..<columns { out[c, r] = self[r, c] } }
        return out
    }

    func trace() -> Double {
        guard isSquare else { return 0 }
        return (0..<rows).reduce(0) { $0 + self[$1, $1] }
    }

    var isSquare: Bool { rows > 0 && rows == columns }

    var isIdentity: Bool {
        guard isSquare else { return false }
        for r in 0..<rows {
            for c in 0..<columns {
                if r == c, self[r, c] != 1 { return false }
                if r != c, self[r, c] != 0 { return false }
            }
        }
        return true
    }

    var isSymmetric: Bool {
        guard isSquare else { return false }
        for r in 0..<rows {
            for c in (r + 1)..<columns where self[r, c] != self[c, r] { return false }
        }
        return true
    }

    func minorMatrix(removeRow rr: Int, removeColumn cc: Int) -> Matrix {
        guard rows > 1, columns > 1 else { return Matrix() }
        var outRows: [[Double]] = []
        for r in 0..<rows where r != rr {
            var row: [Double] = []
            for c in 0..<columns where c != cc { row.append(self[r, c]) }
            outRows.append(row)
        }
        var out = Matrix(rows: max(outRows.count, 0), columns: outRows.first?.count ?? 0)
        out.grid = outRows
        return out
    }

    func determinant() -> Double {
        guard isSquare else { return 0 }
        if rows == 1 { return self[0, 0] }
        if rows == 2 { return self[0, 0] * self[1, 1] - self[0, 1] * self[1, 0] }
        var det = 0.0
        for c in 0..<columns {
            det += (c % 2 == 0 ? 1 : -1) * self[0, c] * minorMatrix(removeRow: 0, removeColumn: c).determinant()
        }
        return det
    }

    static func identity(_ n: Int) -> Matrix {
        var m = Matrix(rows: n, columns: n)
        if n > 0 { for i in 0..<n { m[i, i] = 1 } }
        return m
    }

    static func zero(rows: Int, columns: Int) -> Matrix { Matrix(rows: rows, columns: columns) }

    func power(_ exponent: Int) -> Matrix {
        guard isSquare, exponent >= 0 else { return Matrix() }
        if exponent == 0 { return .identity(rows) }
        var result = Matrix.identity(rows)
        var base = self
        var exp = exponent
        while exp > 0 {
            if exp % 2 == 1 { result = result * base }
            base = base * base
            exp /= 2
        }
        return result
    }

    func inverse() -> Matrix {
        guard isSquare else { return Matrix() }
        let det = determinant()
        guard abs(det) > 1e-9 else { return Matrix() }
        if rows == 1 {
            var m = Matrix(rows: 1, columns: 1)
            m[0, 0] = 1 / self[0, 0]
            return m
        }
        var cof = Matrix(rows: rows, columns: columns)
        for r in 0..<rows {
            for c in 0..<columns {
                let sign = ((r + c) % 2 == 0) ? 1.0 : -1.0
                cof[r, c] = sign * minorMatrix(removeRow: r, removeColumn: c).determinant()
            }
        }
        let adj = cof.transpose()
        var inv = Matrix(rows: rows, columns: columns)
        for r in 0..<rows { for c in 0..<columns { inv[r, c] = adj[r, c] / det } }
        return inv
    }

    mutating func convertToUpperTriangle() {
        let n = min(rows, columns)
        for r in 0..<max(n - 1, 0) {
            if self[r, r] == 0 {
                for k in (r + 1)..<rows where self[k, r] != 0 {
                    grid.swapAt(r, k)
                    break
                }
            }
            if self[r, r] == 0 { continue }
            for p in (r + 1)..<rows {
                let factor = self[p, r] / self[r, r]
                for q in r..<columns { self[p, q] -= factor * self[r, q] }
            }
        }
    }

    mutating func convertToLowerTriangle() {
        let n = min(rows, columns)
        guard n > 0 else { return }
        for r in stride(from: n - 1, through: 1, by: -1) {
            if self[r, r] == 0 {
                for k in stride(from: r - 1, through: 0, by: -1) where self[k, r] != 0 {
                    grid.swapAt(r, k)
                    break
                }
            }
            if self[r, r] == 0 { continue }
            for p in stride(from: r - 1, through: 0, by: -1) {
                let factor = self[p, r] / self[r, r]
                for q in stride(from: columns - 1, through: 0, by: -1) { self[p, q] -= factor * self[r, q] }
            }
        }
    }

    var description: String {
        guard rows > 0, columns > 0 else { return "Empty Matrix" }
        return grid.map { row in row.map { String(format: "%.2f", $0) }.joined(separator: " ") }.joined(separator: "\n")
    }
}

// MARK: - Shared Helpers
func parseIntArray(_ text: String) -> [Int] {
    text.split(whereSeparator: { $0 == "," || $0 == " " || $0 == "\n" || $0 == "\t" })
        .compactMap { Int($0) }
}

func parseDoubleArray(_ text: String) -> [Double] {
    text.split(whereSeparator: { $0 == "," || $0 == " " || $0 == "\n" || $0 == "\t" })
        .compactMap { Double($0) }
}

func parsePolynomial(_ text: String) -> Polynomial {
    let lines = text.split(separator: "\n")
    var terms: [PolynomialTerm] = []
    for line in lines {
        let parts = line.split(whereSeparator: { $0 == "," || $0 == " " || $0 == "\t" }).compactMap { Int($0) }
        if parts.count >= 2 { terms.append(.init(coefficient: parts[0], power: parts[1])) }
    }
    return Polynomial(terms)
}

func parseMatrix(_ text: String) -> Matrix {
    let rows = text.split(separator: "\n").map { row in
        row.split(whereSeparator: { $0 == "," || $0 == " " || $0 == "\t" }).compactMap { Double($0) }
    }.filter { !$0.isEmpty }
    guard let first = rows.first else { return Matrix() }
    guard rows.allSatisfy({ $0.count == first.count }) else { return Matrix() }
    var m = Matrix(rows: rows.count, columns: first.count)
    m.grid = rows
    return m
}

// MARK: - Reusable Views
struct SectionCard<Content: View>: View {
    let title: String
    @ViewBuilder var content: Content

    var body: some View {
        VStack(alignment: .leading, spacing: 12) {
            Text(title)
                .font(.headline)
            content
        }
        .padding()
        .background(.thinMaterial)
        .clipShape(RoundedRectangle(cornerRadius: 18))
    }
}

struct ResultBox: View {
    let text: String
    var body: some View {
        ScrollView {
            Text(text)
                .font(.system(.body, design: .monospaced))
                .frame(maxWidth: .infinity, alignment: .leading)
                .padding(12)
        }
        .frame(minHeight: 100)
        .background(Color.secondary.opacity(0.12))
        .clipShape(RoundedRectangle(cornerRadius: 14))
    }
}

// MARK: - Fraction View
struct FractionView: View {
    @State private var n1 = "1"
    @State private var d1 = "2"
    @State private var n2 = "3"
    @State private var d2 = "4"
    @State private var result = ""

    var f1: Fraction { Fraction(Int(n1) ?? 0, Int(d1) ?? 1) }
    var f2: Fraction { Fraction(Int(n2) ?? 0, Int(d2) ?? 1) }

    var body: some View {
        ScrollView {
            VStack(spacing: 16) {
                SectionCard(title: "Fraction Input") {
                    Grid(alignment: .leading, horizontalSpacing: 12, verticalSpacing: 12) {
                        GridRow {
                            Text("Fraction 1")
                            TextField("Numerator", text: $n1).textFieldStyle(.roundedBorder).keyboardType(.numbersAndPunctuation)
                            TextField("Denominator", text: $d1).textFieldStyle(.roundedBorder).keyboardType(.numbersAndPunctuation)
                        }
                        GridRow {
                            Text("Fraction 2")
                            TextField("Numerator", text: $n2).textFieldStyle(.roundedBorder).keyboardType(.numbersAndPunctuation)
                            TextField("Denominator", text: $d2).textFieldStyle(.roundedBorder).keyboardType(.numbersAndPunctuation)
                        }
                    }
                }

                SectionCard(title: "Operations") {
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 3), spacing: 12) {
                        Button("Add") { result = (f1 + f2).description }
                        Button("Subtract") { result = (f1 - f2).description }
                        Button("Multiply") { result = (f1 * f2).description }
                        Button("Divide") { result = (f1 / f2).description }
                        Button("Copy F1") { result = f1.description }
                        Button("Equality") { result = f1 == f2 ? "both are same" : "both aint same" }
                    }
                    .buttonStyle(.borderedProminent)
                }

                SectionCard(title: "Result") { ResultBox(text: result) }
            }
            .padding()
        }
        .navigationTitle("Fractions")
    }
}

// MARK: - Complex View
struct ComplexView: View {
    @State private var r1 = "0"
    @State private var i1 = "0"
    @State private var r2 = "0"
    @State private var i2 = "0"
    @State private var result = ""

    var c1: ComplexNumber { ComplexNumber(Double(r1) ?? 0, Double(i1) ?? 0) }
    var c2: ComplexNumber { ComplexNumber(Double(r2) ?? 0, Double(i2) ?? 0) }

    var body: some View {
        ScrollView {
            VStack(spacing: 16) {
                SectionCard(title: "Complex Numbers") {
                    Grid {
                        GridRow {
                            Text("Complex 1")
                            TextField("Real", text: $r1).textFieldStyle(.roundedBorder)
                            TextField("Imaginary", text: $i1).textFieldStyle(.roundedBorder)
                        }
                        GridRow {
                            Text("Complex 2")
                            TextField("Real", text: $r2).textFieldStyle(.roundedBorder)
                            TextField("Imaginary", text: $i2).textFieldStyle(.roundedBorder)
                        }
                    }
                }
                SectionCard(title: "Operations") {
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 3), spacing: 12) {
                        Button("Add") { result = (c1 + c2).description }
                        Button("Subtract") { result = (c1 - c2).description }
                        Button("Multiply") { result = (c1 * c2).description }
                        Button("Copy C1") { result = c1.description }
                        Button("Equality") { result = c1 == c2 ? "both complex are same" : "both complex aint same" }
                    }
                    .buttonStyle(.borderedProminent)
                }
                SectionCard(title: "Result") { ResultBox(text: result) }
            }
            .padding()
        }
        .navigationTitle("Complex")
    }
}

// MARK: - Polynomial View
struct PolynomialView: View {
    @State private var p1Text = "3 2\n2 1\n1 0"
    @State private var p2Text = "1 1\n4 0"
    @State private var xValue = "2"
    @State private var result = ""

    var p1: Polynomial { parsePolynomial(p1Text) }
    var p2: Polynomial { parsePolynomial(p2Text) }

    var body: some View {
        ScrollView {
            VStack(spacing: 16) {
                SectionCard(title: "Polynomial Input") {
                    Text("Enter each term as: coefficient power")
                        .font(.subheadline)
                        .foregroundStyle(.secondary)
                    TextEditor(text: $p1Text).frame(height: 120).overlay(RoundedRectangle(cornerRadius: 12).stroke(.gray.opacity(0.3)))
                    TextEditor(text: $p2Text).frame(height: 120).overlay(RoundedRectangle(cornerRadius: 12).stroke(.gray.opacity(0.3)))
                    TextField("x for evaluation", text: $xValue).textFieldStyle(.roundedBorder).keyboardType(.numbersAndPunctuation)
                }
                SectionCard(title: "Operations") {
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 2), spacing: 12) {
                        Button("Display P1") { result = p1.description }
                        Button("Display P2") { result = p2.description }
                        Button("P1 + P2") { result = (p1 + p2).description }
                        Button("P1 - P2") { result = (p1 - p2).description }
                        Button("P1 × P2") { result = (p1 * p2).description }
                        Button("Evaluate P1") { result = "P1(\(Int(xValue) ?? 0)) = \(p1.evaluate(at: Int(xValue) ?? 0))" }
                        Button("P1 / P2") { result = p1.division(by: p2).description }
                        Button("P1 % P2") { result = p1.remainder(by: p2).description }
                        Button("Copy P1") { result = p1.description }
                        Button("Compare") { result = p1 == p2 ? "both are same" : "both aint same" }
                        Button("Derivative") { result = "P1' = \(p1.derivative())\nP2' = \(p2.derivative())" }
                        Button("Integral") { result = "∫P1 dx = \(p1.displayIntegration())\n∫P2 dx = \(p2.displayIntegration())" }
                    }
                    .buttonStyle(.borderedProminent)
                }
                SectionCard(title: "Result") { ResultBox(text: result) }
            }
            .padding()
        }
        .navigationTitle("Polynomial")
    }
}

// MARK: - Set View
struct SetView: View {
    @State private var setAText = "1,2,3"
    @State private var setBText = "3,4,5"
    @State private var result = ""

    var setA: IntSetModel { IntSetModel(parseIntArray(setAText)) }
    var setB: IntSetModel { IntSetModel(parseIntArray(setBText)) }

    var body: some View {
        ScrollView {
            VStack(spacing: 16) {
                SectionCard(title: "Set Input") {
                    TextField("Set A", text: $setAText).textFieldStyle(.roundedBorder)
                    TextField("Set B", text: $setBText).textFieldStyle(.roundedBorder)
                    Text("Use commas or spaces between values.")
                        .font(.caption)
                        .foregroundStyle(.secondary)
                }
                SectionCard(title: "Operations") {
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 2), spacing: 12) {
                        Button("Copy A") { result = setA.description }
                        Button("Union") { result = (setA + setB).description }
                        Button("Subtraction") { result = (setA - setB).description }
                        Button("Intersection") { result = (setA * setB).description }
                        Button("Equality") {
                            let equality = setA == setB ? "both set are same" : "both set aint same"
                            let compare: String
                            if setA < setB { compare = "set A is lesser then set B" }
                            else if setB < setA { compare = "set B is lesser" }
                            else { compare = "same" }
                            result = equality + "\n" + compare
                        }
                        Button("Prefix ++ A") {
                            var a = setA
                            a.prefixIncrement()
                            result = a.description
                        }
                        Button("Postfix ++ A") {
                            let pair = setA.postfixIncremented()
                            result = "returned value: \(pair.old)\nafter postfix: \(pair.new)"
                        }
                    }
                    .buttonStyle(.borderedProminent)
                }
                SectionCard(title: "Result") { ResultBox(text: result) }
            }
            .padding()
        }
        .navigationTitle("Sets")
    }
}

// MARK: - Matrix View
struct MatrixView: View {
    @State private var m1Text = "1 2\n3 4"
    @State private var m2Text = "5 6\n7 8"
    @State private var scalarText = "2"
    @State private var rowText = "9 10"
    @State private var columnText = "9 10"
    @State private var removeRowText = "0"
    @State private var removeColumnText = "0"
    @State private var powerText = "2"
    @State private var minorRowText = "0"
    @State private var minorColumnText = "0"
    @State private var identitySizeText = "3"
    @State private var zeroRowsText = "2"
    @State private var zeroColumnsText = "3"
    @State private var result = ""

    var m1: Matrix { parseMatrix(m1Text) }
    var m2: Matrix { parseMatrix(m2Text) }

    var body: some View {
        ScrollView {
            VStack(spacing: 16) {
                SectionCard(title: "Matrix Input") {
                    Text("Enter rows on new lines, values separated by spaces.")
                        .font(.subheadline)
                        .foregroundStyle(.secondary)
                    TextEditor(text: $m1Text).frame(height: 120).overlay(RoundedRectangle(cornerRadius: 12).stroke(.gray.opacity(0.3)))
                    TextEditor(text: $m2Text).frame(height: 120).overlay(RoundedRectangle(cornerRadius: 12).stroke(.gray.opacity(0.3)))
                }

                SectionCard(title: "Arithmetic & Comparison") {
                    TextField("Scalar", text: $scalarText).textFieldStyle(.roundedBorder)
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 2), spacing: 12) {
                        Button("Copy M1") { result = m1.description }
                        Button("M1 + M2") { result = (m1 + m2).description }
                        Button("M1 - M2") { result = (m1 - m2).description }
                        Button("M1 × M2") { result = (m1 * m2).description }
                        Button("M1 × Scalar") { result = (m1 * (Int(scalarText) ?? 1)).description }
                        Button("M1 / Scalar") { result = (m1 / (Int(scalarText) ?? 1)).description }
                        Button("Unary -M1") { result = (-m1).description }
                        Button("Equality") { result = m1 == m2 ? "both matrix are same" : "both aint same" }
                        Button("Prefix ++M1") { var x = m1; x.preIncrement(); result = x.description }
                        Button("Postfix ++M1") { let pair = m1.postIncremented(); result = "before:\n\(pair.old)\n\nafter:\n\(pair.new)" }
                        Button("Prefix --M1") { var x = m1; x.preDecrement(); result = x.description }
                        Button("Postfix --M1") { let pair = m1.postDecremented(); result = "before:\n\(pair.old)\n\nafter:\n\(pair.new)" }
                    }
                    .buttonStyle(.borderedProminent)
                }

                SectionCard(title: "Add / Remove") {
                    TextField("New Row", text: $rowText).textFieldStyle(.roundedBorder)
                    TextField("New Column", text: $columnText).textFieldStyle(.roundedBorder)
                    HStack {
                        TextField("Remove Row", text: $removeRowText).textFieldStyle(.roundedBorder)
                        TextField("Remove Column", text: $removeColumnText).textFieldStyle(.roundedBorder)
                    }
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 2), spacing: 12) {
                        Button("Add Row") {
                            var x = m1
                            x.addRow(parseDoubleArray(rowText))
                            result = x.description
                        }
                        Button("Add Column") {
                            var x = m1
                            x.addColumn(parseDoubleArray(columnText))
                            result = x.description
                        }
                        Button("Remove Row") {
                            var x = m1
                            x.removeRow(Int(removeRowText) ?? 0)
                            result = x.description
                        }
                        Button("Remove Column") {
                            var x = m1
                            x.removeColumn(Int(removeColumnText) ?? 0)
                            result = x.description
                        }
                    }
                    .buttonStyle(.borderedProminent)
                }

                SectionCard(title: "Matrix Functions") {
                    HStack {
                        TextField("Power", text: $powerText).textFieldStyle(.roundedBorder)
                        TextField("Minor Row", text: $minorRowText).textFieldStyle(.roundedBorder)
                        TextField("Minor Column", text: $minorColumnText).textFieldStyle(.roundedBorder)
                    }
                    HStack {
                        TextField("Identity Size", text: $identitySizeText).textFieldStyle(.roundedBorder)
                        TextField("Zero Rows", text: $zeroRowsText).textFieldStyle(.roundedBorder)
                        TextField("Zero Columns", text: $zeroColumnsText).textFieldStyle(.roundedBorder)
                    }
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 2), spacing: 12) {
                        Button("Transpose") { result = m1.transpose().description }
                        Button("Trace") { result = String(m1.trace()) }
                        Button("Is Square") { result = m1.isSquare ? "it is a square matrix" : "it is not a square matrix" }
                        Button("Is Identity") { result = m1.isIdentity ? "it is a identity matrix" : "it is not a identity matrix" }
                        Button("Is Symmetric") { result = m1.isSymmetric ? "it is a symmetric matrix" : "it is not a symmetric matrix" }
                        Button("Determinant") { result = String(m1.determinant()) }
                        Button("Inverse") { result = m1.inverse().description }
                        Button("Minor") { result = m1.minorMatrix(removeRow: Int(minorRowText) ?? 0, removeColumn: Int(minorColumnText) ?? 0).description }
                        Button("Power") { result = m1.power(Int(powerText) ?? 0).description }
                        Button("Identity Matrix") { result = Matrix.identity(Int(identitySizeText) ?? 0).description }
                        Button("Zero Matrix") { result = Matrix.zero(rows: Int(zeroRowsText) ?? 0, columns: Int(zeroColumnsText) ?? 0).description }
                        Button("Upper Triangle") { var x = m1; x.convertToUpperTriangle(); result = x.description }
                        Button("Lower Triangle") { var x = m1; x.convertToLowerTriangle(); result = x.description }
                    }
                    .buttonStyle(.borderedProminent)
                }

                SectionCard(title: "Result") { ResultBox(text: result) }
            }
            .padding()
        }
        .navigationTitle("Matrix")
    }
}

// MARK: - Big Integer View
struct BigIntegerView: View {
    @State private var a = "123456789123456789"
    @State private var b = "987654321"
    @State private var result = ""

    var bigA: BigInteger { BigInteger(a) }
    var bigB: BigInteger { BigInteger(b) }

    var body: some View {
        ScrollView {
            VStack(spacing: 16) {
                SectionCard(title: "Big Integer Input") {
                    TextField("Big Integer A", text: $a).textFieldStyle(.roundedBorder)
                    TextField("Big Integer B", text: $b).textFieldStyle(.roundedBorder)
                }
                SectionCard(title: "Operations") {
                    LazyVGrid(columns: Array(repeating: GridItem(.flexible()), count: 2), spacing: 12) {
                        Button("A + B") { result = (bigA + bigB).description }
                        Button("A - B") { result = (bigA - bigB).description }
                        Button("Copy A") { result = bigA.description }
                        Button("Compare") {
                            if bigA == bigB { result = "both big integer are same" }
                            else if bigA < bigB { result = "both aint same\nbig integer A is less then big integer B" }
                            else { result = "both aint same\nbig integer B is less then big integer A" }
                        }
                    }
                    .buttonStyle(.borderedProminent)
                }
                SectionCard(title: "Result") { ResultBox(text: result) }
            }
            .padding()
        }
        .navigationTitle("Big Integer")
    }
}

// MARK: - Root App UI
struct ContentView: View {
    var body: some View {
        TabView {
            NavigationStack { FractionView() }
                .tabItem { Label("Fraction", systemImage: "divide.circle") }
            NavigationStack { ComplexView() }
                .tabItem { Label("Complex", systemImage: "sum") }
            NavigationStack { PolynomialView() }
                .tabItem { Label("Polynomial", systemImage: "function") }
            NavigationStack { SetView() }
                .tabItem { Label("Sets", systemImage: "square.stack.3d.up") }
            NavigationStack { MatrixView() }
                .tabItem { Label("Matrix", systemImage: "tablecells") }
            NavigationStack { BigIntegerView() }
                .tabItem { Label("BigInt", systemImage: "textformat.123") }
        }
    }
}
/*
@main
struct ScientificCalculatorIOSApp: App {
    var body: some Scene {
        WindowGroup {
            ContentView()
        }
    }
}
*/
