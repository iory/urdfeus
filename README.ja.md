# urdfeus

![PyPI](https://img.shields.io/pypi/v/urdfeus.svg)
![Python Versions](https://img.shields.io/pypi/pyversions/urdfeus.svg)
[![Build Status](https://github.com/iory/urdfeus/actions/workflows/test.yml/badge.svg?branch=main)](https://github.com/iory/urdfeus/actions)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.23880883.svg)](https://doi.org/10.5281/zenodo.23880883)

[English](README.md) | 日本語

> 英語版（[README.md](README.md)）が正本です。内容が食い違う場合は英語版を参照してください。

URDF ⇄ EusLisp を相互変換するPythonライブラリ

[![eus2urdf gallery](docs/eus2urdf-gallery.gif)](https://iory.github.io/urdfeus/)

`eus2urdf`で変換したjskeusの全モデル（ロボット・物体・シーン）をブラウザで閲覧・操作・ダウンロードできます → **<https://iory.github.io/urdfeus/>**

## ブラウザで歩かせる

[![MuJoCoの中で歩く12機](docs/walking-robots.webp)](https://iory.github.io/urdfeus/walk/)

ギャラリーにある脚ロボット84機（二脚・四脚・六脚）を、パソコンやスマートフォンから前後左右と旋回で動かせます → **<https://iory.github.io/urdfeus/walk/>**

歩くのはシミュレーションの中だけです。ブラウザ内のMuJoCo（WebAssembly）で、学習した方策が関節を動かします。動画はそのうちの12機で、実時間です。

## ブラウザで変換する（インストール不要）

手元のモデルをその場で相互変換できます → **<https://iory.github.io/urdfeus/convert/>**

`urdfeus`がWebAssembly（Pyodide）として動くため、Pythonの環境構築が要りません。変換はすべてブラウザ内で完結するので、**ファイルはどこにもアップロードされません**。

### URDF → EusLisp

URDFをドラッグ&ドロップすると必要なメッシュが一覧表示されるので、「Select files」か「Select directory」でメッシュを渡してください。ファイル名を手がかりに`package://`のパスへ自動で突き合わせるので、メッシュの入ったフォルダごと指定して構いません。URDFとメッシュが同じフォルダにあるなら、フォルダごとドロップするだけで済みます。

### EusLisp → URDF

`.l`をドロップすると、その場でURDFパッケージに変換し**3Dで表示**します。関節はスライダで動かせ、`package.xml` + `urdf/` + `meshes/`一式をzipでダウンロードできます。生成モデル（`euscollada`/`urdfeus`のロボット、jskeusの物体モデル）は幾何情報をファイル内に持っているので、メッシュを別途渡す必要はありません。

**GitHubのURLを貼るだけでも変換できます。** ファイルページのURL（`https://github.com/<owner>/<repo>/blob/<ref>/<path>.l`）を貼ると`raw.githubusercontent.com`に読み替えて取得します。リンクをドロップしても同じです。

`?url=`を付ければ、開いた時点で取得と変換まで走ります（URLはパーセントエンコードしてください）。モデルをそのまま共有できます：

```
https://iory.github.io/urdfeus/convert/?url=https%3A%2F%2Fgithub.com%2Fowner%2Frepo%2Fblob%2Fmain%2Frobot.l
```

取得はブラウザからの直接アクセスなので、CORSを許可しているホストに限られます（GitHubのrawは許可しています）。それ以外のURLは失敗するので、ファイルを落としてドロップしてください。

`irteusgl`はネイティブプログラムなのでブラウザでは動きません。代わりに`.l`を直接読む[静的パーサ](#eus2urdfのバックエンド)を使います。コードでリンクを組み立てるモデルや、他ファイルを`load`するシーンはこの経路では読めないので、[インストール](#インストール)した`eus2urdf`（irteusgl経由）を使ってください。

初回のみPython実行環境（約33MB）を取得するため数秒かかります。2回目以降はブラウザのキャッシュが効きます。

`--voxel-size`によるメッシュ簡素化はopen3dに依存するため、ブラウザでは使えません。

## 概要

`urdfeus`は、ロボット記述ファイル（URDF）をEusLispのロボットモデル定義に変換するツールです。ROS環境で使用されるURDFファイルを、EusLispプログラミング環境で利用できる形式に変換できます。

![URDF to EusLisp conversion](docs/urdf2eus-image.png)

## インストール

Python 3.10以降が必要です。

### uvを使う場合（推奨）

[uv](https://docs.astral.sh/uv/)は高速なPythonパッケージマネージャです。コマンドとして使うだけなら`uv tool`が最も確実です：

```bash
uv tool install urdfeus
uv tool upgrade urdfeus
```

隔離された環境に入り、`~/.local/bin`のshimが絶対パスのインタプリタを指すので、カレントディレクトリにあるチェックアウトに影響されません。

ライブラリとして使う場合は仮想環境に：

```bash
uv venv
source .venv/bin/activate  # Linux/macOS
# .venv\Scripts\activate   # Windows
uv pip install urdfeus
```

オプションの依存関係も含める場合：

```bash
uv pip install "urdfeus[all]"
```

`[all]`が入れるopen3dはPython 3.12以下でのみインストールされます（open3dがcp313以降のホイールを配布していないため）。3.13以降では`urdfeus`本体だけが入り、メッシュ簡素化（`--voxel-size`）が使えません。

### uvxを使う場合（PATHや環境を汚したくない場合）

インストールせずに一度だけ変換したい、`~/.local/bin`にshimを置きたくない、という場合は`uvx`が使えます。実行のたびに一時的な隔離環境が作られ、終わったらキャッシュ以外は残りません。

コマンド名がパッケージ名と違うので`--from urdfeus`が必要です：

```bash
uvx --from urdfeus urdf2eus robot.urdf robot.l
uvx --from urdfeus eus2urdf robot.l output_package_dir
uvx --from urdfeus urdf2eus --doctor
```

オプションの依存関係が要る場合（`--voxel-size`など）：

```bash
uvx --from "urdfeus[all]" urdf2eus robot.urdf robot.l --voxel-size 0.01
```

バージョンを固定したいときは`--from "urdfeus==1.2.1"`のように書けます。`ROS_PACKAGE_PATH`などの環境変数はそのまま引き継がれるので、`package://`の解決も通常どおり動きます。

毎回パッケージの解決が走るので、常用するなら`uv tool install`のほうが向いています。

### pipを使う場合

```bash
pip install urdfeus
```

`pip install --user`は避けてください。`~/.local`に残った古いコピーが、あとから入れた環境を隠すことがあります。

### 開発版

```bash
git clone https://github.com/iory/urdfeus.git
cd urdfeus
uv pip install -e .   # または pip install -e .
```

### ROS環境との関係

`urdf2eus`はROSのPythonインタプリタを必要としません。URDFの`package://`を解決するために`ROS_PACKAGE_PATH`が通っていれば、隔離された仮想環境から実行できます：

```bash
export ROS_PACKAGE_PATH=/path/to/your/ros/workspace
urdf2eus robot.urdf robot.l
```

## 不具合の報告

環境の取り違えが原因の不具合が多いため、報告には実行環境を添えてください：

```bash
urdf2eus --doctor
```

どのPython・どの`urdfeus`・どの`scikit-robot`が実際に読み込まれたかを、バージョンだけでなくパスまで表示します。変換が成功して結果だけがおかしい場合は、生成された`.l`の先頭20行でも同じ情報が得られます。

## 使用方法

### コマンドライン

```bash
# 基本的な変換
urdf2eus robot.urdf robot.l

# YAMLファイルと一緒に変換
urdf2eus robot.urdf robot.l --yaml-path robot.yaml

# カスタムロボット名を指定
urdf2eus robot.urdf robot.l --name my_robot

# メッシュ簡素化オプション付き
urdf2eus robot.urdf robot.l --voxel-size 0.01
```

### Pythonスクリプト

```python
from urdfeus.urdf2eus import urdf2eus

# URDFファイルをEusLispに変換
with open('robot.l', 'w') as f:
    urdf2eus('robot.urdf', fp=f)

# YAMLファイルと一緒に変換
with open('robot.l', 'w') as f:
    urdf2eus('robot.urdf', 'robot.yaml', fp=f)

# カスタムロボット名を指定
with open('robot.l', 'w') as f:
    urdf2eus('robot.urdf', robot_name='my_robot', fp=f)
```

## EusLisp → URDF 変換 (eus2urdf)

`eus2urdf`は、EusLispのロボットモデルをURDF（ROSパッケージ形式）へ変換する逆方向のツールです。
モデルは`irteusgl`で実体化してから抽出するため、`:init`内で手続き的に追加されるリンク・関節（脚や吸盤など）も取りこぼさず変換できます。メッシュは`glvertices`から`trimesh`経由で書き出します（デフォルトは色を保持できる`.glb`）。変換結果は[ギャラリー](https://iory.github.io/urdfeus/)で確認できます。

### 前提

- `irteusgl`（jskeus）がインストールされていること（無い場合は後述の静的パーサが使われます）
- メッシュ書き出しに`trimesh` / `pycollada`（依存に含まれます）

### コマンドライン

```bash
# EusLispモデル -> ROSパッケージ一式 (package.xml + urdf/ + meshes/)
eus2urdf robot.l output_package_dir

# package:// で使うパッケージ名を指定
eus2urdf robot.l output_package_dir --package-name my_robot_description

# ロボット名・コンストラクタ・メッシュ形式を指定
eus2urdf robot.l out --name my_robot --constructor my-robot --mesh-format obj
```

生成物のレイアウト：

```
output_package_dir/
  package.xml
  CMakeLists.txt             # 最小のcatkin定義（catkin build/catkin_makeで通る）
  urdf/<robot>.urdf          # package://<pkg>/meshes/<link>.glb を参照
  meshes/<link>.glb
```

### Pythonスクリプト

```python
from urdfeus.eus2urdf import eus2urdf

urdf_path = eus2urdf('robot.l', 'output_package_dir',
                     package_name='my_robot_description')
```

#### オプション

- `--package-name`: `package://`で参照するROSパッケージ名（既定は出力ディレクトリ名）
- `--name`: `<robot name>`とURDFファイル名（既定はモデルが返すロボット名）
- `--constructor`: EusLispのコンストラクタ関数名（既定はファイル名のstem）
- `--mesh-format`: `trimesh.export`が扱う拡張子（既定`glb`）。`glb`/`ply`/`obj`は面ごとの色を保持。`dae`はtrimeshのColladaエクスポータが色をtextureに潰すため**多色メッシュがグレーになる**（単色メッシュは保持）。`stl`は色なし
- `--draco`: glbメッシュをDraco圧縮（`KHR_draco_mesh_compression`）。頂点色を保ったまま密なメッシュを概ね1桁小さくする。`glb`固定で`DracoPy`が必要（`pip install urdfeus[draco]`）。読み込み側のglTFローダにはDracoデコーダが要る
- `--irteusgl`: 使用する`irteusgl`実行ファイル
- `--backend`: モデルの読み方（後述）

#### 慣性テンソルの扱い

EusLispの`:weight`と`:inertia-tensor`はそのままURDFの`<mass>`と`<inertia>`にします（`g`→`kg`、`g*mm^2`→`kg*m^2`）。ただしjskeusのモデルには、質量を持ちながら慣性テンソルが剛体として成立していないものがあります。

- h3 / h3s / h4 / h6 / h7 / igoid2 / igoid3 / saizo: `:inertia-tensor`がゼロ行列
- macra: 1e-40 相当の placeholder（数値誤差で固有値が負になるものもある）
- human: 長軸まわりだけ`1.0`（他の2軸は`2.07e8`、単位は`g*mm^2`）

質量があって慣性が無い剛体は存在しないので、こういうリンクを渡されたインポータは、そのボディを拒否するか、質量から作った既定テンソルを黙って代入します。後者はロボットと何の関係もない値です。そこでurdfeusは、テンソルが正定値でない、主慣性モーメントが三角不等式を満たさない、メッシュの大きさと質量に対して小さすぎる、のいずれかなら、**そのリンクのメッシュから一様密度で慣性を計算し直します**。質量と重心は宣言された値のままです。

書き換えたリンクは変換時に一覧で警告し、URDFにも理由をコメントで残します。

```xml
<link name="root">
  <!-- inertia recomputed by urdfeus: all-zero inertia tensor -->
  <inertial>
```

メッシュが無くて計算もできないリンクは、成立しないテンソルを書く代わりに`<inertial>`自体を出力しません（これも警告します）。

#### eus2urdfのバックエンド

モデルを読む経路は2つあります。

| `--backend` | 読み方 | 対応範囲 |
| --- | --- | --- |
| `irteusgl` | `irteusgl`でモデルを実体化してダンプ | どんなモデルでも読める。EusLispのインストールが必要 |
| `static` | `.l`ファイルを直接パースする（`urdfeus.eus_parse`） | 生成モデル限定。EusLispは不要 |
| `auto`（既定） | `irteusgl`がPATHにあればそちら、無ければ`static` | |

`static`が読めるのは**生成された**モデルです。`euscollada`/`urdfeus`がURDF・colladaから吐いたロボット（`gl::glvertices`で幾何を持つもの）と、jskeusの物体モデル（`faceset`で幾何を持つもの）が該当します。手書きでリンクを計算するモデルや、他ファイルを`load`するシーン（`*-scene.l`）は読めず、その旨のエラーになります（黙って一部だけ変換することはありません）。

`static`は`:assoc`や`:newcoords`といったEusLispの座標系の意味論を再現しており、jskeusの全モデル651個で`irteusgl`のダンプと突き合わせて検証しています（641個が完全一致、2個は下限が正のジョイントに関する差でURDFとしては等価、8個はシーンで対象外）。

```bash
# EusLispが入っていない環境でも変換できる
eus2urdf robot.l out --backend static
```

```python
from urdfeus.eus_parse import parse_eus_model

data = parse_eus_model('robot.l')   # irteusgl不要。dumpと同じ辞書が返る
```

#### ジオメトリの扱い

- colladaボディは`glvertices`から、`make-cube`等で生成されたプレーンなbody（例：`:init`で追加される可視化用の脚キューブや吸盤）は各faceを三角形分割してメッシュ化します。いずれもメッシュとして書き出されます。
- プレーンbodyのface三角形分割は凸面を仮定します（プリミティブ形状では成立）。

#### 往復（eus -> URDF -> eus）の検証

`tests/urdfeus_tests/test_roundtrip.py`が、モデルをEusLispからURDFへ、URDFからEusLispへ戻し、両端の`irteusgl`ダンプを突き合わせます。単位や規約のずれは片道だけ見ると妥当に見えてしまうので、戻してから比べます（`g*mm^2`と`kg*m^2`の1e9、度とラジアン、mmとm、軸の符号）。

`dump-robot`は全関節をゼロにしてからダンプするため、比較対象はゼロ姿勢での運動学パラメータ一式（リンク姿勢・関節軸・種類・可動範囲）です。これが一致すれば他の姿勢の順運動学も一致するので、関節角をランダムに振るテストは置いていません。

往復で変わることを許しているのは2点だけです。名前は`:torso-waist-y`が`torso_waist_y`にサニタイズされるので、`eus2urdf`と同じ対応表で突き合わせます。そして剛体として成立しない慣性テンソルを持つリンクは、計算し直されたテンソルで戻ってきます（URDF内のコメントが付いているリンクを慣性の比較から外しています）。

### 生成されたEusLispファイルの使用

```lisp
;; EusLisp環境での使用例
(load "robot.l")
(setq *robot* (robot))  ; URDFのロボット名または--nameで指定した名前
(send *robot* :angle-vector)

;; カスタム名を指定した場合
(load "robot.l")
(setq *robot* (my_robot))  ; --name my_robot で生成した場合
(send *robot* :angle-vector)
```

### ロボット名の制約

`--name`オプションで指定するロボット名は、EusLispの識別子として有効である必要があります：

- 文字または`_`で始まる
- 文字、数字、`_`、`-`のみ使用可能
- EusLispの予約語（`if`, `defun`, `nil`など）は使用不可
- 空文字列やスペースを含む名前は使用不可

**有効な例**: `my_robot`, `robot-v1`, `MyRobot`, `_robot`, `robot123`
**無効な例**: `123robot`, `robot name`, `robot.name`, `if`, `defun`

## YAMLファイル

ロボットの関節グループ、エンドエフェクタ、初期ポーズを設定できます。

### PR2ロボットの設定例

実際の[PR2設定ファイル](https://github.com/iory/urdfeus/blob/main/tests/urdfeus_tests/pr2.yaml)を参考にした例：

```yaml
# 関節グループの定義
torso:
  - torso_lift_joint : torso-waist-z

larm:
  - l_shoulder_pan_joint   : larm-collar-y
  - l_shoulder_lift_joint  : larm-shoulder-p
  - l_upper_arm_roll_joint : larm-shoulder-r
  - l_elbow_flex_joint     : larm-elbow-p
  - l_forearm_roll_joint   : larm-elbow-r
  - l_wrist_flex_joint     : larm-wrist-p
  - l_wrist_roll_joint     : larm-wrist-r

rarm:
  - r_shoulder_pan_joint   : rarm-collar-y
  - r_shoulder_lift_joint  : rarm-shoulder-p
  - r_upper_arm_roll_joint : rarm-shoulder-r
  - r_elbow_flex_joint     : rarm-elbow-p
  - r_forearm_roll_joint   : rarm-elbow-r
  - r_wrist_flex_joint     : rarm-wrist-p
  - r_wrist_roll_joint     : rarm-wrist-r

head:
  - head_pan_joint  : head-neck-y
  - head_tilt_joint : head-neck-p

# エンドエフェクタ座標系
larm-end-coords: 
  parent : l_gripper_tool_frame
  rotate : [0, 1, 0, 0]

rarm-end-coords:
  parent : r_gripper_tool_frame
  rotate : [0, 1, 0, 0]

head-end-coords:
  translate : [0.08, 0, 0.13]
  rotate    : [0, 1, 0, 90]

# 事前定義ポーズ
angle-vector:
  reset-manip-pose : [300.0, 75.0, 50.0, 110.0, -110.0, -20.0, -10.0, -10.0, -75.0, 50.0, -110.0, -110.0, 20.0, -10.0, -10.0, 0.0, 50.0]
  reset-pose : [50.0, 60.0, 74.0, 70.0, -120.0, 20.0, -30.0, 180.0, -60.0, 74.0, -70.0, -120.0, -20.0, -30.0, 180.0, 0.0, 0.0]
```

### グループ定義の効果

YAMLファイルでグループを定義すると、EusLispで以下のようなメソッドが使用できるようになります：

```lisp
;; PR2ロボットの例
(setq *robot* (pr2))

;; 右腕の現在の関節角度を取得
(send *robot* :rarm :angle-vector)
;; => #f(-60.0 74.0 -70.0 -120.0 -20.0 -30.0 180.0)

;; 右腕の関節リストを取得
(send *robot* :rarm :joint-list)
;; => (#<rotational-joint r_shoulder_pan_joint> 
;;     #<rotational-joint r_shoulder_lift_joint> ...)

;; 関節名を取得
(send-all (send *robot* :rarm :joint-list) :name)
;; => ("r_shoulder_pan_joint" "r_shoulder_lift_joint" 
;;     "r_upper_arm_roll_joint" "r_elbow_flex_joint" ...)

;; 右腕の関節角度を設定
(send *robot* :rarm :angle-vector #f(0 0 0 -90 0 0 0))

;; 事前定義ポーズの使用
(send *robot* :reset-pose)
```

### 設定項目の詳細

#### 関節グループ
- `グループ名`: ロボットの部位名（rarm, larm, head など）
- `関節名 : EusLisp関節名`: URDFの関節名とEusLispでの関節名のマッピング

#### エンドエフェクタ座標系
- `parent`: 座標系を取り付ける親リンク名
- `translate`: [x, y, z] 平行移動（メートル単位）
- `rotate`: [x, y, z, angle] 回転軸ベクトルと角度（度単位）

#### 事前定義ポーズ
- `angle-vector`: ポーズ名と対応する関節角度リスト
- 関節角度は度単位で指定
- 関節の順序はYAMLファイル内の関節グループの定義順序に従う

## 依存関係

- Python 3.10+
- scikit-robot
- trimesh
- numpy

## 引用

研究でurdfeusを使った場合は引用をお願いします。下のDOIは常に[Zenodo](https://doi.org/10.5281/zenodo.23880883)上の最新版を指します（各リリースにも個別のDOIがあります）。GitHubの「Cite this repository」ボタンからも他の形式で取得できます。

```bibtex
@software{urdfeus,
  author    = {Yanokura, Iori and Matsuo, Kento and Yamaguchi, Naoya},
  title     = {urdfeus: URDF ⇄ EusLisp converter},
  publisher = {Zenodo},
  doi       = {10.5281/zenodo.23880883},
  url       = {https://doi.org/10.5281/zenodo.23880883}
}
```

## ライセンス

MIT License

## 貢献

プルリクエストやイシューの報告を歓迎します。

## 関連プロジェクト

- [scikit-robot](https://github.com/iory/scikit-robot) - Pythonロボットモデリングライブラリ
- [EusLisp](https://github.com/euslisp/EusLisp) - Lispベースのロボットプログラミング言語