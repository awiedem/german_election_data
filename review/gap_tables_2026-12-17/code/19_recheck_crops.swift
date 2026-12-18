import Foundation
import Vision
import AppKit
// third reading: every cell of a failed row, cut out of the 300 dpi page and enlarged four times
// usage: recheck jobs.tsv png_dir > recheck.tsv ; job = table, page, row y, kind, column, file, x0, y0, x1, y1
let lines = try! String(contentsOfFile: CommandLine.arguments[1], encoding: .utf8).split(separator: "\n").map { $0.split(separator: "\t").map(String.init) }
let byFile = Dictionary(grouping: lines, by: { $0[5] }); let lock = NSLock()
let files = byFile.keys.sorted()
DispatchQueue.concurrentPerform(iterations: files.count) { i in autoreleasepool {
  let f = files[i]
  guard let im = NSImage(contentsOfFile: CommandLine.arguments[2] + "/" + f), let cg = im.cgImage(forProposedRect: nil, context: nil, hints: nil) else { return }
  for j in byFile[f]! {
    let x0 = Double(j[6])!, y0 = Double(j[7])!, x1 = Double(j[8])!, y1 = Double(j[9])!
    guard let c = cg.cropping(to: CGRect(x: x0, y: y0, width: x1-x0, height: y1-y0)) else { continue }
    let k = 4.0, pad = 60.0, W = Int((x1-x0)*k + 2*pad), H = Int((y1-y0)*k + 2*pad)
    let ctx = CGContext(data: nil, width: W, height: H, bitsPerComponent: 8, bytesPerRow: 0, space: CGColorSpaceCreateDeviceGray(), bitmapInfo: 0)!
    ctx.setFillColor(gray: 1, alpha: 1); ctx.fill(CGRect(x: 0, y: 0, width: W, height: H)); ctx.interpolationQuality = .high
    ctx.draw(c, in: CGRect(x: pad, y: pad, width: (x1-x0)*k, height: (y1-y0)*k))
    let r = VNRecognizeTextRequest(); r.recognitionLevel = .accurate; r.usesLanguageCorrection = false; r.recognitionLanguages = ["en-US"]
    try? VNImageRequestHandler(cgImage: ctx.makeImage()!, options: [:]).perform([r])
    let s = (r.results ?? []).sorted { $0.boundingBox.minX < $1.boundingBox.minX }.compactMap { $0.topCandidates(1).first?.string }.joined(separator: " ")
    lock.lock(); print(([j[0], j[1], j[2], j[3], j[4], s]).joined(separator: "\t")); lock.unlock()
  }
} }
