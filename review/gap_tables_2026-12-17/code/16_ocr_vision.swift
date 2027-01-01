import Foundation
import Vision
import AppKit
// usage: ocr out_dir img... ; one tsv per image: x0 y0 x1 y1 conf text (pixels, top-left origin), one line per token
let args = CommandLine.arguments
for p in args.dropFirst(2) {
  autoreleasepool {
    guard let im = NSImage(contentsOfFile: p), let cg = im.cgImage(forProposedRect: nil, context: nil, hints: nil) else { print("bad", p); return }
    let r = VNRecognizeTextRequest(); r.recognitionLevel = .accurate; r.usesLanguageCorrection = false; r.recognitionLanguages = ["de-DE"]; r.minimumTextHeight = 0.004
    let W = Double(cg.width), H = Double(cg.height); var out = ""
    // horizontal bands, overlapping, so that small print keeps its resolution
    let n = 4
    for b in 0..<n {
      let y0 = max(0.0, Double(b)/Double(n) - 0.01), y1 = min(1.0, Double(b+1)/Double(n) + 0.01)
      let c = cg.cropping(to: CGRect(x: 0, y: y0*H, width: W, height: (y1-y0)*H))!
      try? VNImageRequestHandler(cgImage: c, options: [:]).perform([r])
      for o in r.results ?? [] {
        guard let t = o.topCandidates(1).first else { continue }
        let s = t.string
        for w in s.split(separator: " ") {
          guard let bx = try? t.boundingBox(for: w.startIndex..<w.endIndex)?.boundingBox else { continue }
          let h = (y1-y0)*H
          out += String(format: "%.0f\t%.0f\t%.0f\t%.0f\t%d\t%.2f\t", bx.minX*W, y0*H + (1-bx.maxY)*h, bx.maxX*W, y0*H + (1-bx.minY)*h, b, t.confidence) + w + "\n"
        }
      }
    }
    let name = (p as NSString).lastPathComponent.replacingOccurrences(of: ".png", with: ".tsv")
    try? out.write(toFile: args[1] + "/" + name, atomically: true, encoding: .utf8)
  }
}
