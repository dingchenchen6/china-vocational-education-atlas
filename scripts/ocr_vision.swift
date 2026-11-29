// 用 macOS Vision 对统计年鉴表格图片做 OCR，输出 "x\ty\tw\th\ttext"（归一化坐标）
// OCR yearbook table images with Apple Vision; print normalized boxes + text.
import Foundation
import Vision
import AppKit
let path = CommandLine.arguments[1]
guard let img = NSImage(contentsOfFile: path),
      let cg = img.cgImage(forProposedRect: nil, context: nil, hints: nil) else { exit(1) }
let req = VNRecognizeTextRequest()
req.recognitionLevel = .accurate
req.recognitionLanguages = ["zh-Hans", "en-US"]
req.usesLanguageCorrection = false
let h = VNImageRequestHandler(cgImage: cg, options: [:])
try h.perform([req])
for o in req.results ?? [] {
  guard let c = o.topCandidates(1).first else { continue }
  let b = o.boundingBox
  print(String(format: "%.4f\t%.4f\t%.4f\t%.4f\t", b.minX, 1 - b.maxY, b.width, b.height) + c.string)
}
