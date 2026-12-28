# OOV 対応 Oracle（`--enableOovOracle`）クイックスタート

既存の語彙 Oracle（`Embedding.csv`）に未登録の未知語（OOV：例「コーギー」「柴犬」「炊飯器」「スマートウォッチ」など）に対し、日本語 BERT（`tohoku-nlp/bert-base-japanese-v3`）と学習済み双曲錐生成器（`JP_HEC_82k_cfixed`、3 シード球面平均）を用いて 10 次元の双曲座標を動的に生成し、語彙的含意を判定する機能です。

- **フラグは `--enableOovOracle` の 1 つだけ**（`--enableOracle` も自動で有効化され、推奨閾値 `0.45` が自動適用されます）。
- **既知語同士**：既存 `Embedding.csv` のみで即座に判定します（Python / BERT は起動しません）。
- **未知語を含むペア**：既知語は `Embedding.csv` の固定アンカー座標を保ったまま、未登録語だけをオンデマンドで BERT → 10 次元双曲空間へ射影して判定します。
- **完全オプトイン**：`--enableOovOracle` を指定しない場合、従来の `lightblue` のビルド・動作（`--enableOracle` 等）には一切影響しません（Python 環境も不要です）。

---

## 1. セットアップ（初回のみ）

`lightblue` をビルド済みで、環境変数 `LIGHTBLUE` が設定されている状態で以下を実行します。

```bash
export LIGHTBLUE=/path/to/lightblue/
cd "$LIGHTBLUE"

# 専用仮想環境 (.venv-oov) 作成・Python 依存導入・Embedding.csv / OOV モデル重み取得を一括実行
scripts/setup-oov-oracle.sh
```

> **手動で個別に行う場合**：
> - 既存辞書：`scripts/fetch-oracle-embedding.sh`（`$LIGHTBLUE/data/Embedding.csv`）
> - OOV モデル重み（約 1.1 MB）：`scripts/fetch-oov-models.sh`（`$LIGHTBLUE/data/oov_models/`）
> - 既存の Python 環境を使いたい場合：`pip install -r scripts/requirements-oov-oracle.txt` を実行し、`LIGHTBLUE_OOV_PYTHON=/path/to/python` を設定できます（未設定時は `$LIGHTBLUE/.venv-oov/bin/python` が存在すれば自動優先し、無ければ `PATH` 上の `python3` を使います）。

---

## 2. 動作確認コマンド

### (A) テキスト出力（`-s text`）で新語 3 問を試す

`コーギー`・`柴犬`・`スマートウォッチ` はいずれも `Embedding.csv` に未登録の語です。

```bash
./lightblue jp jsem -s text -f - \
  --beam 16 --maxdepth 5 --maxtime 10000 \
  --enableOovOracle <<'EOF'
<?xml version="1.0" encoding="utf-8"?>
<jsem-dataset>
  <problem answer="Yes" inference_type="entailment" jsem_id="NEW_01" language="jp">
    <p idx="1"><script>太郎はコーギーだ。</script></p>
    <h><script>太郎は動物だ。</script></h>
  </problem>
  <problem answer="Yes" inference_type="entailment" jsem_id="NEW_02" language="jp">
    <p idx="1"><script>太郎は柴犬だ。</script></p>
    <h><script>太郎は動物だ。</script></h>
  </problem>
  <problem answer="Unknown" inference_type="entailment" jsem_id="NEW_03" language="jp">
    <p idx="1"><script>太郎はスマートウォッチを買った。</script></p>
    <h><script>太郎は動物を買った。</script></h>
  </problem>
</jsem-dataset>
EOF
```

期待される判定：`NEW_01 = Yes`、`NEW_02 = Yes`、`NEW_03 = Unk`（3/3 正解）。  
※ 初回実行時のみ HuggingFace から `tohoku-nlp/bert-base-japanese-v3` がダウンロードされます。2 回目以降はローカルキャッシュから数秒で起動し、同一プロセス内の 2 語目以降の未知語は約 0.1〜0.2 秒で生成されます。

### (B) Express（ブラウザ表示：`-s express`）で 1 問を試す

※ Express で証明木を表示する際は `--nproof 1`（または `--nproof 5`）を指定してください。

```bash
./lightblue jp jsem --jsemid NEW_01 -s express -f - \
  --beam 16 --nproof 1 --maxdepth 5 --maxtime 10000 \
  --enableOovOracle <<'EOF'
<?xml version="1.0" encoding="utf-8"?>
<jsem-dataset>
  <problem answer="Yes" inference_type="entailment" jsem_id="NEW_01" language="jp">
    <p idx="1"><script>太郎はコーギーだ。</script></p>
    <h><script>太郎は動物だ。</script></h>
  </problem>
</jsem-dataset>
EOF
```

---

## 3. 詳細設定（上級者・検証用、すべて任意）

通常の利用では `--enableOovOracle` 以外の指定は不要です。動作を調整したい場合のみ、以下の環境変数で上書きできます。

| 環境変数 | 既定値 | 説明 |
|---|---|---|
| `LIGHTBLUE_OOV_THRESHOLD` | `0.45` | OOV 側の含意採用閾値（`(0, 1)` の範囲） |
| `LIGHTBLUE_OOV_PYTHON` | `$LIGHTBLUE/.venv-oov/bin/python` または `python3` | 動的ワーカーを実行する Python パス |
| `LIGHTBLUE_OOV_DEVICE` | `auto`（`cuda` → `mps` → `cpu`） | BERT 推論デバイス（`auto` / `cpu` / `mps` / `cuda`） |
| `JP_HEC_MODEL_DIR` | `$LIGHTBLUE/data/oov_models` | 学習済みモデル重みの配置ディレクトリ |
| `LIGHTBLUE_OOV_WORKER` | `$LIGHTBLUE/scripts/jp_hec_oov_worker.py` | 動的ワーカーのスクリプトパス |
| `LIGHTBLUE_OOV_EMBEDDING` | `$LIGHTBLUE/data/Embedding_OOV_HEC.csv`（任意） | 事前計算済み OOV キャッシュ CSV を併用する場合のパス |

> **実行デバイスに関する注記**：学習済み重み（`JP_HEC_82k_cfixed`）は Apple Silicon（MPS）環境で抽出した BERT 特徴で学習されています。CPU / CUDA 環境でも同一コマンドで動作しますが、数値計算の微小差により境界付近のスコアがわずかに異なる場合があります（`コーギー⇒動物`・`柴犬⇒動物`・`スマートウォッチ⇒動物` の 3 問はいずれも CPU / MPS 双方で既定閾値 `0.45` にて正しく判定されます）。
