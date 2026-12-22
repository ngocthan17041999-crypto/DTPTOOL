using System;
using System.Collections.Generic;
using System.Drawing;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Windows;
using System.Windows.Controls;
using System.Windows.Documents;
using System.Windows.Forms;
using System.Windows.Forms.Integration;
using System.Windows.Input;
using System.Windows.Media;
using System.Windows.Media.Effects;
using System.Windows.Shapes;
using System.Windows.Threading;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.ApplicationServices.Core;
using Autodesk.AutoCAD.DatabaseServices;
using AcEd = Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using Autodesk.AutoCAD.Windows;
using Microsoft.Win32;
using Application = Autodesk.AutoCAD.ApplicationServices.Application;
using Exception = System.Exception;
using Registry = Microsoft.Win32.Registry;
using RegistryKey = Microsoft.Win32.RegistryKey;
using DoubleCollection = System.Windows.Media.DoubleCollection;
using TextAlignment = System.Windows.TextAlignment;
using Visibility = System.Windows.Visibility;

[assembly: ExtensionApplication(typeof(PC_All_UI.Plugin))]

namespace PC_All_UI;

internal static class Ui
{
	private sealed class Block
	{
		public string Title;

		public string Scope;

		public Action<StackPanel> Build;

		public string[] Labels;

		public Action[] Runs;
	}

	private sealed class DimSection
	{
		public Border View;

		public StackPanel Body;
	}

	private sealed class DeclarationRow
	{
		public string Group;

		public string Label;

		public string Key;

		public string Kind;

		public string Value;

		public string Status;

		public bool Required;

		public bool Declared;

		public bool Valid;
	}

	private sealed class Seg
	{
		public List<double[]> P = new List<double[]>();

		public System.Windows.Media.Brush B = System.Windows.Media.Brushes.White;
	}

	private static System.Windows.Media.Brush bg = new SolidColorBrush(System.Windows.Media.Color.FromRgb(10, 23, 37));

	private static System.Windows.Media.Brush panel = new SolidColorBrush(System.Windows.Media.Color.FromRgb(20, 39, 58));

	private static System.Windows.Media.Brush teal = new SolidColorBrush(System.Windows.Media.Color.FromRgb(45, 220, 190));

	private static System.Windows.Media.Brush muted = new SolidColorBrush(System.Windows.Media.Color.FromRgb(174, 195, 212));

	private static System.Windows.Media.Brush red = new SolidColorBrush(System.Windows.Media.Color.FromRgb(226, 68, 68));

	private static System.Windows.Window window;

	private static ContentControl host;

	private static TextBlock status;

	private static string pcSharedPath;

	private static bool pubMode = false;

	private static bool bldKho = false;

	private static int bldSeq = 0;

	private static string setupPageId;

	private static object refreshView;

	private static Action refreshAction;

	private static string bundledSharedPath = System.IO.Path.Combine(System.IO.Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location), "PC_Shared.lsp");

	private static bool tableMode = false;

	private static string paramScope = null;

	private static readonly string[] DimIds = new string[11]
	{
		"spk", "spkw", "spkbm", "smoke", "heat", "beam", "apx", "smbm", "btn", "exit",
		"emg"
	};

	private static DispatcherTimer syncTimer;

	private static string lastSig = "";

	private static string[] sigKeys;

	private static System.Windows.Media.Brush warn = new SolidColorBrush(System.Windows.Media.Color.FromRgb(byte.MaxValue, 107, 107));

	private static System.Windows.Media.Brush lineBr = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));

	private static string areaText = "Vùng quét chọn";

	private static bool areaPicked;

	private static TextBlock areaNote;

	private static Dictionary<string, System.Windows.Controls.Control> fireFields = new Dictionary<string, System.Windows.Controls.Control>();

	private static string firePageId;

	private static PaletteSet pal;

	private static ContentControl palHost;

	private static TextBlock palStatus;

	private static ScrollViewer palScroll;

	private static string palSec = "ALL";

	private static PaletteSet par;

	private static ContentControl parHost;

	private static TextBlock parStatus;

	private static ScrollViewer parScroll;

	private static string parSec = "PCCC";

	private static string PKey(string k)
	{
		if (paramScope != null)
		{
			return "UI_" + paramScope + "_" + k;
		}
		return null;
	}

	private static string RegOr(string k, string d)
	{
		string text = RegGet(k);
		if (text.Length <= 0)
		{
			return d;
		}
		return text;
	}

	private static void ResetFields()
	{
		fireFields = new Dictionary<string, System.Windows.Controls.Control>();
	}

	private static TextBlock T(string x, double size, System.Windows.Media.Brush c, bool bold)
	{
		TextBlock textBlock = new TextBlock();
		textBlock.Text = x;
		textBlock.FontSize = size;
		textBlock.Foreground = c;
		textBlock.FontWeight = (bold ? FontWeights.SemiBold : FontWeights.Normal);
		textBlock.Margin = new Thickness(2.0, 3.0, 2.0, 3.0);
		textBlock.TextWrapping = TextWrapping.Wrap;
		return textBlock;
	}

	private static System.Windows.Controls.Button Action(string text)
	{
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = text;
		button.Background = teal;
		button.Foreground = new SolidColorBrush(System.Windows.Media.Color.FromRgb(5, 22, 29));
		button.BorderThickness = new Thickness(0.0);
		button.FontWeight = FontWeights.Bold;
		button.FontSize = 12.0;
		button.Padding = new Thickness(22.0, 9.0, 22.0, 9.0);
		button.Margin = new Thickness(0.0, 0.0, 0.0, 7.0);
		button.HorizontalContentAlignment = System.Windows.HorizontalAlignment.Center;
		button.Cursor = System.Windows.Input.Cursors.Hand;
		return button;
	}

	private static Border Card(UIElement child)
	{
		Border border = new Border();
		border.Background = panel;
		border.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		border.BorderThickness = new Thickness(1.0);
		border.CornerRadius = new CornerRadius(4.0);
		border.Padding = new Thickness(9.0, 6.0, 9.0, 6.0);
		border.Margin = new Thickness(0.0, 0.0, 0.0, 7.0);
		border.Child = child;
		return border;
	}

	private static DimSection DimGroup(string title, bool startOpen = false)
	{
		return MakeGroup(title, teal, collapsible: true);
	}

	private static DimSection MakeGroup(string title, System.Windows.Media.Brush headBrush, bool collapsible = false)
	{
		DimSection dimSection = new DimSection();
		dimSection.Body = new StackPanel
		{
			Margin = new Thickness(0.0, 0.0, 0.0, 0.0)
		};
		DimSection dimSection2 = dimSection;
		StackPanel stackPanel = new StackPanel();
		if (collapsible)
		{
			Grid headGrid = new Grid();
			headGrid.ColumnDefinitions.Add(new ColumnDefinition());
			headGrid.ColumnDefinitions.Add(new ColumnDefinition
			{
				Width = GridLength.Auto
			});
			TextBlock headText = T(title, 13.0, headBrush, bold: true);
			Grid.SetColumn(headText, 0);
			headGrid.Children.Add(headText);
			TextBlock arrow = T("▾", 13.0, headBrush, bold: true);
			arrow.VerticalAlignment = VerticalAlignment.Center;
			Grid.SetColumn(arrow, 1);
			headGrid.Children.Add(arrow);
			Border headBorder = new Border
			{
				Background = System.Windows.Media.Brushes.Transparent,
				Cursor = System.Windows.Input.Cursors.Hand,
				ToolTip = "Bấm để thu gọn / mở rộng",
				Child = headGrid
			};
			StackPanel bodyRef = dimSection2.Body;
			headBorder.MouseLeftButtonUp += (object s, System.Windows.Input.MouseButtonEventArgs e) =>
			{
				bool open = bodyRef.Visibility == Visibility.Visible;
				bodyRef.Visibility = (open ? Visibility.Collapsed : Visibility.Visible);
				arrow.Text = (open ? "▸" : "▾");
			};
			stackPanel.Children.Add(headBorder);
		}
		else
		{
			stackPanel.Children.Add(T(title, 13.0, headBrush, bold: true));
		}
		stackPanel.Children.Add(new Border
		{
			Height = 2.0,
			Background = red,
			Margin = new Thickness(0.0, 2.0, 0.0, 6.0)
		});
		stackPanel.Children.Add(dimSection2.Body);
		dimSection2.View = new Border
		{
			Background = panel,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0),
			CornerRadius = new CornerRadius(4.0),
			Padding = new Thickness(12.0, 8.0, 12.0, 10.0),
			Margin = new Thickness(0.0, 0.0, 0.0, 9.0),
			Child = stackPanel
		};
		return dimSection2;
	}

	private static StackPanel FixedDimGroup(string title, UIElement mid = null, UIElement right = null)
	{
		StackPanel stackPanel = new StackPanel();
		stackPanel.Margin = new Thickness(0.0, 0.0, 0.0, 8.0);
		StackPanel stackPanel2 = stackPanel;
		if (mid == null && right == null)
		{
			stackPanel2.Children.Add(T(title, 13.0, teal, bold: true));
		}
		else
		{
			Grid grid = new Grid();
			grid.ColumnDefinitions.Add(new ColumnDefinition
			{
				Width = GridLength.Auto
			});
			grid.ColumnDefinitions.Add(new ColumnDefinition());
			grid.ColumnDefinitions.Add(new ColumnDefinition
			{
				Width = GridLength.Auto
			});
			TextBlock textBlock = T(title, 13.0, teal, bold: true);
			textBlock.VerticalAlignment = VerticalAlignment.Center;
			Grid.SetColumn(textBlock, 0);
			grid.Children.Add(textBlock);
			if (mid != null)
			{
				FrameworkElement frameworkElement = mid as FrameworkElement;
				if (frameworkElement != null)
				{
					frameworkElement.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
					frameworkElement.Margin = new Thickness(12.0, 0.0, 6.0, 0.0);
					frameworkElement.VerticalAlignment = VerticalAlignment.Center;
				}
				Grid.SetColumn(mid, 1);
				grid.Children.Add(mid);
			}
			if (right != null)
			{
				Grid.SetColumn(right, 2);
				grid.Children.Add(right);
			}
			stackPanel2.Children.Add(grid);
		}
		stackPanel2.Children.Add(new Border
		{
			Height = 2.0,
			Background = red,
			Margin = new Thickness(0.0, 2.0, 0.0, 5.0)
		});
		return stackPanel2;
	}

	private static UIElement NavRow(string title, string sub, Action action)
	{
		return NavRowC(title, sub, action, teal);
	}

	private static UIElement NavRowC(string title, string sub, Action action, System.Windows.Media.Brush accent)
	{
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(T(title, 12.0, System.Windows.Media.Brushes.White, bold: true));
		if (!string.IsNullOrEmpty(sub))
		{
			stackPanel.Children.Add(T(sub, 10.0, muted, bold: false));
		}
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = stackPanel;
		button.Background = panel;
		button.Foreground = System.Windows.Media.Brushes.White;
		button.BorderBrush = lineBr;
		button.BorderThickness = new Thickness(0.0, 1.0, 1.0, 1.0);
		button.Padding = new Thickness(8.0, 6.0, 8.0, 6.0);
		button.HorizontalContentAlignment = System.Windows.HorizontalAlignment.Stretch;
		button.Cursor = System.Windows.Input.Cursors.Hand;
		System.Windows.Controls.Button button2 = button;
		button2.Click += (object s, RoutedEventArgs e) =>
		{
			action();
		};
		Border border = new Border();
		border.BorderBrush = accent;
		border.BorderThickness = new Thickness(4.0, 0.0, 0.0, 0.0);
		border.Margin = new Thickness(0.0, 0.0, 0.0, 6.0);
		border.Child = button2;
		return border;
	}

	private static ControlTemplate FlatTemplate(System.Windows.Media.Brush hover)
	{
		FrameworkElementFactory bd = new FrameworkElementFactory(typeof(Border));
		bd.Name = "bd";
		bd.SetValue(Border.BackgroundProperty, new TemplateBindingExtension(System.Windows.Controls.Control.BackgroundProperty));
		bd.SetValue(Border.BorderBrushProperty, new TemplateBindingExtension(System.Windows.Controls.Control.BorderBrushProperty));
		bd.SetValue(Border.BorderThicknessProperty, new TemplateBindingExtension(System.Windows.Controls.Control.BorderThicknessProperty));
		bd.SetValue(Border.PaddingProperty, new TemplateBindingExtension(System.Windows.Controls.Control.PaddingProperty));
		bd.SetValue(Border.CornerRadiusProperty, new CornerRadius(3.0));
		FrameworkElementFactory cp = new FrameworkElementFactory(typeof(ContentPresenter));
		cp.SetValue(FrameworkElement.HorizontalAlignmentProperty, System.Windows.HorizontalAlignment.Stretch);
		cp.SetValue(FrameworkElement.VerticalAlignmentProperty, VerticalAlignment.Center);
		bd.AppendChild(cp);
		ControlTemplate ct = new ControlTemplate(typeof(System.Windows.Controls.Button));
		ct.VisualTree = bd;
		Trigger tr = new Trigger();
		tr.Property = UIElement.IsMouseOverProperty;
		tr.Value = true;
		tr.Setters.Add(new Setter(Border.BackgroundProperty, hover, "bd"));
		ct.Triggers.Add(tr);
		return ct;
	}

	private static UIElement NavRowBig(string title, string sub, Action action)
	{
		System.Windows.Media.Brush accent = new SolidColorBrush(System.Windows.Media.Color.FromRgb(75, 123, byte.MaxValue));
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(T(title, 14.0, System.Windows.Media.Brushes.White, bold: true));
		if (!string.IsNullOrEmpty(sub))
		{
			stackPanel.Children.Add(T(sub, 10.0, muted, bold: false));
		}
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = stackPanel;
		button.Background = new SolidColorBrush(System.Windows.Media.Color.FromRgb(28, 58, 88));
		button.Foreground = System.Windows.Media.Brushes.White;
		button.BorderBrush = accent;
		button.BorderThickness = new Thickness(0.0, 1.0, 1.0, 1.0);
		button.Padding = new Thickness(14.0, 12.0, 14.0, 12.0);
		button.HorizontalContentAlignment = System.Windows.HorizontalAlignment.Stretch;
		button.Cursor = System.Windows.Input.Cursors.Hand;
		button.Template = FlatTemplate(new SolidColorBrush(System.Windows.Media.Color.FromRgb(36, 74, 112)));
		button.Click += (object s, RoutedEventArgs e) =>
		{
			action();
		};
		Border border = new Border();
		border.BorderBrush = accent;
		border.BorderThickness = new Thickness(6.0, 0.0, 0.0, 0.0);
		border.Margin = new Thickness(0.0, 0.0, 0.0, 10.0);
		border.Effect = new DropShadowEffect
		{
			BlurRadius = 8.0,
			ShadowDepth = 2.0,
			Opacity = 0.5,
			Color = System.Windows.Media.Colors.Black
		};
		border.Child = button;
		return border;
	}

	private static FrameworkElement RowOf(FrameworkElement c)
	{
		FrameworkElement cur = c;
		while (cur.Parent is FrameworkElement pe && !(pe is StackPanel))
		{
			cur = pe;
		}
		return cur;
	}

	// [MOI] Nut nho "nap lai PC_Shared" dat canh nut QUAY LAI o moi trang
	private static System.Windows.Controls.Button ReloadMini()
	{
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = "⟳ PC_Shared";
		button.ToolTip = "Nạp lại PC_Shared + PC_Xuong + PC_CongCong (giữ Ctrl khi bấm để chọn PC_Shared.lsp khác)";
		button.Background = panel;
		button.Foreground = muted;
		button.BorderBrush = lineBr;
		button.BorderThickness = new Thickness(1.0);
		button.FontSize = 9.0;
		button.Padding = new Thickness(6.0, 3.0, 6.0, 3.0);
		button.Margin = new Thickness(6.0, 0.0, 0.0, 8.0);
		button.VerticalAlignment = System.Windows.VerticalAlignment.Top;
		button.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		button.Cursor = System.Windows.Input.Cursors.Hand;
		button.Click += Load_Click;
		return button;
	}

	private static FrameworkElement BackRow(System.Windows.Controls.Button back)
	{
		StackPanel stackPanel = new StackPanel();
		stackPanel.Orientation = System.Windows.Controls.Orientation.Horizontal;
		stackPanel.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		stackPanel.Children.Add(back);
		stackPanel.Children.Add(ReloadMini());
		return stackPanel;
	}

	private static System.Windows.Controls.Button BackButton()
	{
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = "‹  QUAY LẠI";
		button.Background = panel;
		button.Foreground = teal;
		button.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		button.BorderThickness = new Thickness(1.0);
		button.Padding = new Thickness(10.0, 6.0, 10.0, 6.0);
		button.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		button.Cursor = System.Windows.Input.Cursors.Hand;
		button.Margin = new Thickness(0.0, 0.0, 0.0, 8.0);
		System.Windows.Controls.Button button2 = button;
		button2.Click += (object s, RoutedEventArgs e) =>
		{
			ShowHome();
		};
		return button2;
	}

	private static UIElement Page(string title, StackPanel content)
	{
		return PageB(title, content, () =>
		{
			ShowHome();
		}, null);
	}

	private static UIElement PageB(string title, StackPanel content, Action back, string backText)
	{
		Grid grid = new Grid();
		grid.RowDefinitions.Add(new RowDefinition
		{
			Height = GridLength.Auto
		});
		grid.RowDefinitions.Add(new RowDefinition());
		StackPanel stackPanel = new StackPanel();
		stackPanel.Margin = new Thickness(2.0, 0.0, 2.0, 8.0);
		StackPanel stackPanel2 = stackPanel;
		if (back != null)
		{
			System.Windows.Controls.Button button = new System.Windows.Controls.Button();
			button.Content = backText ?? "‹  QUAY LẠI";
			button.Background = panel;
			button.Foreground = teal;
			button.BorderBrush = lineBr;
			button.BorderThickness = new Thickness(1.0);
			button.FontWeight = FontWeights.SemiBold;
			button.FontSize = 11.0;
			button.Padding = new Thickness(11.0, 5.0, 11.0, 5.0);
			button.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
			button.Cursor = System.Windows.Input.Cursors.Hand;
			button.Margin = new Thickness(0.0, 0.0, 0.0, 8.0);
			System.Windows.Controls.Button button2 = button;
			button2.Click += (object s, RoutedEventArgs e) =>
			{
				back();
			};
			stackPanel2.Children.Add(BackRow(button2));
		}
		stackPanel2.Children.Add(T(title, 17.0, teal, bold: true));
		Grid.SetRow(stackPanel2, 0);
		grid.Children.Add(stackPanel2);
		ScrollViewer scrollViewer = new ScrollViewer();
		scrollViewer.Content = content;
		scrollViewer.VerticalScrollBarVisibility = ScrollBarVisibility.Auto;
		scrollViewer.HorizontalScrollBarVisibility = ScrollBarVisibility.Disabled;
		ScrollViewer element = scrollViewer;
		Grid.SetRow(element, 1);
		grid.Children.Add(element);
		return grid;
	}

	private static void SetStatus(string t)
	{
		if (status != null)
		{
			status.Text = t;
		}
		if (palStatus != null)
		{
			palStatus.Text = t;
		}
		if (parStatus != null)
		{
			parStatus.Text = t;
		}
	}

	// Trả focus về vùng vẽ: nếu focus còn nằm trên bảng giao diện (palette / cửa sổ WPF) thì AutoCAD
	// không hiện tooltip Dynamic Input (thông báo nổi cạnh con trỏ) cho getpoint / entsel / getcorner của LISP.
	private static void FocusDrawing()
	{
		try
		{
			Autodesk.AutoCAD.Internal.Utils.SetFocusToDwgView();
		}
		catch
		{
		}
	}

	// Gọi lại sau khi WPF xử lý xong cú bấm nút (nút bấm có thể lấy lại focus ngay sau handler)
	private static void FocusDrawingLater()
	{
		try
		{
			Dispatcher.CurrentDispatcher.BeginInvoke(DispatcherPriority.ApplicationIdle, new System.Action(() =>
			{
				FocusDrawing();
			}));
		}
		catch
		{
		}
	}

	private static void Send(string code)
	{
		Document mdiActiveDocument = Application.DocumentManager.MdiActiveDocument;
		if ((DisposableWrapper)(object)mdiActiveDocument == (DisposableWrapper)null)
		{
			System.Windows.MessageBox.Show("Không tìm thấy bản vẽ AutoCAD đang hoạt động.", "PC Tool");
			return;
		}
		if (code != null && code.Length > 700 && code.TrimStart().StartsWith("("))
			{
				// Chuỗi dài bị dòng lệnh AutoCAD cắt -> treo ở "((((_>": ghi ra file tạm rồi (load)
				try
				{
					string tmp = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "pcui_cmd_" + Guid.NewGuid().ToString("N").Substring(0, 8) + ".lsp");
					{
					System.Text.StringBuilder sbu = new System.Text.StringBuilder();
					foreach (char ch in code)
					{
						if (ch > 127) sbu.Append("\\U+" + ((int)ch).ToString("X4"));
						else sbu.Append(ch);
					}
					System.IO.File.WriteAllText(tmp, sbu.ToString(), new System.Text.UTF8Encoding(false));
				}
					string tp = tmp.Replace("\\", "/");
					code = "(progn (load \"" + tp + "\" nil) (vl-catch-all-apply 'vl-file-delete (list \"" + tp + "\")) (princ))";
				}
				catch
				{
				}
			}
			FocusDrawing();
			mdiActiveDocument.SendStringToExecute(code + "\n", true, false, false);
		FocusDrawingLater();
		SetStatus("Đã gửi lệnh vào AutoCAD.");
	}

	private static string LspStr(string x)
	{
		return (x ?? "").Replace("\\", "/").Replace("\"", "\\\"");
	}

	// Bộ LISP mới = PC_Shared.lsp + PC_Xuong.lsp + PC_CongCong.lsp cùng một thư mục (PC_Shared tự nạp hai file loại)
	private static readonly string[] KindLspFiles = new string[2] { "PC_Xuong.lsp", "PC_CongCong.lsp" };

	// Trả về danh sách tên file còn thiếu của bộ 3 file (rỗng = đủ)
	private static List<string> MissingLisp(string sharedPath)
	{
		List<string> list = new List<string>();
		if (string.IsNullOrEmpty(sharedPath))
		{
			list.Add("PC_Shared.lsp");
			list.AddRange(KindLspFiles);
			return list;
		}
		if (!File.Exists(sharedPath))
		{
			list.Add(System.IO.Path.GetFileName(sharedPath));
		}
		string dir = System.IO.Path.GetDirectoryName(sharedPath) ?? "";
		foreach (string f in KindLspFiles)
		{
			if (!File.Exists(System.IO.Path.Combine(dir, f)))
			{
				list.Add(f);
			}
		}
		return list;
	}

	private static bool ChoosePcShared()
	{
		while (true)
		{
			Microsoft.Win32.OpenFileDialog openFileDialog = new Microsoft.Win32.OpenFileDialog();
			openFileDialog.Title = "Chọn PC_Shared.lsp (cùng thư mục với PC_Xuong.lsp và PC_CongCong.lsp)";
			openFileDialog.Filter = "PC_Shared.lsp|PC_Shared.lsp|AutoLISP (*.lsp)|*.lsp";
			openFileDialog.CheckFileExists = true;
			Microsoft.Win32.OpenFileDialog openFileDialog2 = openFileDialog;
			if (openFileDialog2.ShowDialog() != true)
			{
				return false;
			}
			List<string> list = MissingLisp(openFileDialog2.FileName);
			if (list.Count == 0)
			{
				pcSharedPath = openFileDialog2.FileName;
				return true;
			}
			string text = "Thiếu file trong thư mục " + System.IO.Path.GetDirectoryName(openFileDialog2.FileName) + ":\n - " + string.Join("\n - ", list) + "\n\nChọn lại PC_Shared.lsp?";
			if (System.Windows.MessageBox.Show(text, "PC Tool", MessageBoxButton.YesNo, MessageBoxImage.Warning) != MessageBoxResult.Yes)
			{
				return false;
			}
		}
	}

	private static bool EnsurePcPath()
	{
		if (!string.IsNullOrEmpty(pcSharedPath) && MissingLisp(pcSharedPath).Count == 0)
		{
			return true;
		}
		List<string> list = MissingLisp(bundledSharedPath);
		if (list.Count == 0)
		{
			pcSharedPath = bundledSharedPath;
			return true;
		}
		string text = "Thiếu file LISP cạnh DLL (" + System.IO.Path.GetDirectoryName(bundledSharedPath) + "):\n - " + string.Join("\n - ", list) + "\n\nChọn lại PC_Shared.lsp ở thư mục khác?";
		if (System.Windows.MessageBox.Show(text, "PC Tool", MessageBoxButton.YesNo, MessageBoxImage.Warning) != MessageBoxResult.Yes)
		{
			return false;
		}
		return ChoosePcShared();
	}

	private static void Load_Click(object sender, RoutedEventArgs e)
	{
		if (!((Keyboard.Modifiers == ModifierKeys.Control) ? (!ChoosePcShared()) : (!EnsurePcPath())))
		{
			Send("(progn " + LoadPcModules(force: true) + "(princ))");
			if (status != null) status.Text = "Đang nạp lại PC_Shared + PC_Xuong + PC_CongCong, chọn loại: " + (pubMode ? "Nhà công cộng" : "Nhà xưởng / kho") + ". Giữ Ctrl khi bấm để chọn PC_Shared.lsp khác.";
		}
	}

	private static void CommandButton(StackPanel p, string title, string sub, string lisp)
	{
		UIElement element = NavRow(title, sub, () =>
		{
			Send(lisp);
		});
		p.Children.Add(element);
	}

	private static UIElement DimField(string label, System.Windows.Controls.Control c)
	{
		Grid grid = new Grid();
		grid.Margin = new Thickness(0.0, 3.0, 0.0, 3.0);
		Grid grid2 = grid;
		grid2.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(1.0, GridUnitType.Star)
		});
		grid2.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(100.0)
		});
		grid2.Children.Add(T(label, 11.0, muted, bold: false));
		Grid.SetColumn(c, 1);
		grid2.Children.Add(c);
		return grid2;
	}

	private static string LoadPcModules()
	{
		return LoadPcModules(force: false);
	}

	// LISP loại công trình đang chọn trên giao diện: công cộng -> CONGCONG; xưởng và kho dùng chung XUONG
	private static string KindName()
	{
		return pubMode ? "CONGCONG" : "XUONG";
	}

	private static string LoadPcModules(bool force)
	{
		string shared = LspStr(pcSharedPath);
		string dir = LspStr(System.IO.Path.GetDirectoryName(pcSharedPath)) + "/";
		string kind = KindName();
		string kfile = pubMode ? "PC_CongCong.lsp" : "PC_Xuong.lsp";
		string f = force ? "T" : "nil";
		// 1) *rb:dir*  2) nạp PC_Shared (tự nạp 2 file loại) nếu force hoặc chưa nạp  3) force: nạp lại cả 2 file loại
		// 4) PC_Shared lỗi -> dừng  5) pc:use chỉ khi khác loại đang dùng (hoặc force); pc:use trả nil -> báo tên file, dừng lệnh
		string code = @"(setq *rb:dir* ""{DIR}"") "
			+ @"(if (or {F} (null *pc:shared*)) (progn (setq *pcui:r* (vl-catch-all-apply 'load (list ""{SHARED}""))) (if (vl-catch-all-error-p *pcui:r*) (princ (strcat ""\nLoi nap PC_Shared.lsp: "" (vl-catch-all-error-message *pcui:r*) "" [module: "" (cond (*pc:loading*) (T ""?"")) ""]""))))) ";
		if (force)
		{
			code += @"(if (boundp 'pc:loadall) (pc:loadall T)) ";
		}
		code += @"(if (not (boundp 'pc:use)) (progn (princ ""\nKhong nap duoc PC_Shared.lsp - kiem tra file trong thu muc DLL."") (exit))) "
			+ @"(if (or {F} (/= *pc:kind* ""{K}"")) (if (not (pc:use ""{K}"")) (progn (princ ""\n[DTPTOOL] Khong chon duoc loai {K}: thieu hoac loi file {KF}."") (exit)))) ";
		return code.Replace("{DIR}", dir).Replace("{SHARED}", shared).Replace("{F}", f).Replace("{KF}", kfile).Replace("{K}", kind);
	}

	// Gửi ngay (an toàn) việc đổi loại sang AutoCAD khi người dùng đổi radio Xưởng/Kho <-> Công cộng.
	// Không báo lỗi, không hiện hộp thoại: bỏ qua nếu chưa có bản vẽ, AutoCAD đang bận lệnh, hoặc PC_Shared chưa nạp
	// (khi đó LoadPcModules ở lần chạy kế tiếp sẽ chọn đúng loại).
	private static void SyncKindNow()
	{
		try
		{
			Document mdiActiveDocument = Application.DocumentManager.MdiActiveDocument;
			if ((DisposableWrapper)(object)mdiActiveDocument == (DisposableWrapper)null || !mdiActiveDocument.Editor.IsQuiescent)
			{
				return;
			}
			string kind = KindName();
			mdiActiveDocument.SendStringToExecute("(if (and *pc:shared* (boundp 'pc:use) (/= *pc:kind* \"" + kind + "\")) (pc:use \"" + kind + "\"))(princ)\n", true, false, false);
		}
		catch
		{
		}
	}

	private static bool DimOn(string id)
	{
		string text = RegGet("UI_dim_chk_" + id);
		if (text.Length == 0)
		{
			if (id != "apx")
			{
				return id != "smbm";
			}
			return false;
		}
		return text == "1";
	}

	private static string DimScaleText()
	{
		string text = RegGet("UI_dim_scale");
		if (text.Length == 0)
		{
			text = RegGet("DScale");
		}
		if (text.Length != 0)
		{
			return text;
		}
		return "100";
	}

	private static void DimRun()
	{
		DimRunIds(DimIds);
	}

	private static void DimRunIds(string[] pool, bool shared = false, string[] force = null)
	{
		List<string> list = pool.Where((string id) => DimOn(id) || (force != null && force.Contains(id))).ToList();
		int result;
		double result2;
		if (list.Count == 0)
		{
			System.Windows.MessageBox.Show("Chọn ít nhất một mục dim.", "PCDIM");
		}
		else if (!int.TryParse(DimScaleText(), out result) || result < 1)
		{
			System.Windows.MessageBox.Show("Tỷ lệ phải là số nguyên lớn hơn 0.", "PCDIM");
		}
		else if (!double.TryParse(RegOr("UI_dim_off", "600").Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out result2) || result2 < 0.0)
		{
			System.Windows.MessageBox.Show("Khoảng cách tường không hợp lệ.", "PCDIM");
		}
		else if (EnsurePcPath())
		{
			string text = RegOr("UI_dim_pos", "Mặc định");
			string pos = ((text.IndexOf("Trong", StringComparison.OrdinalIgnoreCase) >= 0) ? "in" : "out");
			string text2 = RegOr("UI_dim_unit", "mm");
			string code = "(progn " + LoadPcModules() + "(setq *pcdimui:before* (entlast)" + PubLisp() + " *pcd:usewin* " + (shared ? "T" : "nil") + " *pcd:beamtop* " + (pubMode ? "nil" : "T") + " *pcd:scale* \"" + result.ToString(CultureInfo.InvariantCulture) + "\" *rb:un* \"" + text2 + "\" *pcd:btnoff* " + result2.ToString(CultureInfo.InvariantCulture) + " *pcd:allz* \"" + ((RegOr("UI_dim_all", "1") == "1") ? "1" : "0") + "\" *pcd:pos* " + ((text.IndexOf("Mặc", StringComparison.OrdinalIgnoreCase) >= 0) ? "nil" : ("'(" + string.Join(" ", list.Select((string id) => "(\"" + id + "\" . \"" + pos + "\")")) + ")")) + ") (pcd:runs '(" + string.Join(" ", list.Select((string id) => "\"" + id + "\"")) + ")) (setq *pcdimui:last* nil *pcdimui:e* (if *pcdimui:before* (entnext *pcdimui:before*) (entnext))) (while *pcdimui:e* (if (= \"DIMENSION\" (cdr (assoc 0 (entget *pcdimui:e*)))) (setq *pcdimui:last* (cons (cdr (assoc 5 (entget *pcdimui:e*))) *pcdimui:last*))) (setq *pcdimui:e* (entnext *pcdimui:e*))))";
			Send(code);
		}
	}

	private static void DimUndo_Click(object sender, RoutedEventArgs e)
	{
		Send("(if *pcdimui:last* (progn (setq *pcdimui:n* 0) (rb:ubegin) (foreach *pcdimui:h* *pcdimui:last* (if (setq *pcdimui:e* (handent *pcdimui:h*)) (if (= \"DIMENSION\" (cdr (assoc 0 (entget *pcdimui:e*)))) (progn (entdel *pcdimui:e*) (setq *pcdimui:n* (1+ *pcdimui:n*)))))) (rb:uend) (setq *pcdimui:last* nil) (princ (strcat \"\\nDa xoa \" (itoa *pcdimui:n*) \" DIM cua lan PCDIM gan nhat.\"))) (princ \"\\nKhong co lan PCDIM nao gan day de xoa.\"))");
	}

	private static void ShowHome()
	{
		StackPanel stackPanel = new StackPanel();
		DimSection dimSection3 = DimGroup("THIẾT KẾ");
		dimSection3.Body.Children.Add(NavRowBig("A  Hệ thống chữa cháy (PCCC)", null, () =>
		{
			ShowSprinkler();
		}));
		dimSection3.Body.Children.Add(NavRowBig("B  Hệ thống báo cháy (PCBC)", null, () =>
		{
			ShowFire();
		}));
		dimSection3.Body.Children.Add(NavRowBig("C  Đèn exit / sự cố (PCEX)", null, () =>
		{
			ShowExit();
		}));
		dimSection3.Body.Children.Add(NavRowBig("D  Dim khoảng cách (PCDIM)", null, () =>
		{
			ShowDim();
		}));
		stackPanel.Children.Add(dimSection3.View);
		DimSection dimSection2 = DimGroup("KHAI BÁO · THÔNG SỐ");
		dimSection2.Body.Children.Add(NavRow("Bảng khai báo · Tool Palette", "Layer, block của mọi hệ thống · bảng riêng neo cạnh bản vẽ", () =>
		{
			ShowPalette("ALL");
		}));
		dimSection2.Body.Children.Add(NavRow("Bảng thông số · Tool Palette", "Thông số của PCCC / PCBC / PCEX / DIM · bảng riêng cỡ lớn", () =>
		{
			ShowParamPalette("PCCC");
		}));
		dimSection2.Body.Children.Add(NavRow("Kiểm tra khai báo (PCKTRA)", "In kết quả kiểm tra vào command line", () =>
		{
			RunNative("PCKTRA");
		}));
		stackPanel.Children.Add(dimSection2.View);
		DimSection dimSection = DimGroup("THANH ĐIỀU KHIỂN CHUNG");
		System.Windows.Controls.Button button = Action("NẠP / NẠP LẠI PC_Shared.lsp");
		button.Margin = new Thickness(0.0);
		button.Click += Load_Click;
		dimSection.Body.Children.Add(button);
		stackPanel.Children.Add(dimSection.View);
		System.Windows.Controls.Button button2 = FlatBtn("CÔNG CỤ KHÁC ›", muted);
		button2.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		button2.Click += (object s, RoutedEventArgs e) =>
		{
			ShowTools();
		};
		stackPanel.Children.Add(button2);
		host.Content = PageB("PC TOOL · BẢNG CHỌN", stackPanel, null, null);
	}

	private static string RegGet(string k)
	{
		using RegistryKey registryKey = Registry.CurrentUser.OpenSubKey("Software\\RAIBLOCK");
		object obj = registryKey?.GetValue(k);
		if (obj == null)
		{
			return "";
		}
		string text = Convert.ToString(obj, CultureInfo.InvariantCulture);
		int num = text.IndexOf('\0');
		if (num >= 0)
		{
			text = text.Substring(0, num);
		}
		return text.Trim();
	}

	private static void RegSet(string k, string v)
	{
		using RegistryKey registryKey = Registry.CurrentUser.CreateSubKey("Software\\RAIBLOCK");
		registryKey.SetValue(k, v ?? "", RegistryValueKind.String);
	}

	private static string Ask(string title, string label, string cur)
	{
		System.Windows.Window w = new System.Windows.Window
		{
			Title = title,
			Width = 380.0,
			SizeToContent = SizeToContent.Height,
			WindowStartupLocation = WindowStartupLocation.CenterScreen,
			Background = bg,
			ResizeMode = ResizeMode.NoResize,
			FontFamily = new System.Windows.Media.FontFamily("Segoe UI")
		};
		try
		{
			if (window != null && window.IsVisible)
			{
				w.Owner = window;
			}
		}
		catch
		{
		}
		StackPanel stackPanel = new StackPanel();
		stackPanel.Margin = new Thickness(12.0);
		StackPanel stackPanel2 = stackPanel;
		stackPanel2.Children.Add(T(label, 11.0, System.Windows.Media.Brushes.White, bold: false));
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = (cur ?? ""),
			Padding = new Thickness(4.0),
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			Margin = new Thickness(2.0, 4.0, 2.0, 8.0)
		};
		stackPanel2.Children.Add(tb);
		string res = null;
		StackPanel stackPanel3 = new StackPanel();
		stackPanel3.Orientation = System.Windows.Controls.Orientation.Horizontal;
		stackPanel3.HorizontalAlignment = System.Windows.HorizontalAlignment.Right;
		StackPanel stackPanel4 = stackPanel3;
		System.Windows.Controls.Button button = Action("LƯU");
		button.Margin = new Thickness(0.0, 0.0, 6.0, 0.0);
		button.Click += (object s, RoutedEventArgs e) =>
		{
			res = tb.Text.Trim();
			w.Close();
		};
		System.Windows.Controls.Button button2 = new System.Windows.Controls.Button();
		button2.Content = "HỦY";
		button2.Padding = new Thickness(11.0, 8.0, 11.0, 8.0);
		System.Windows.Controls.Button button3 = button2;
		button3.Click += (object s, RoutedEventArgs e) =>
		{
			w.Close();
		};
		stackPanel4.Children.Add(button);
		stackPanel4.Children.Add(button3);
		stackPanel2.Children.Add(stackPanel4);
		w.Content = stackPanel2;
		tb.Focus();
		w.ShowDialog();
		return res;
	}

	private static string PickCmd(string kind, string key, string label)
	{
		return kind switch
		{
			"BL" => "(kb:pickblklist " + Lq(key) + ")", 
			"LM" => "(kb:pickmain)", 
			"L" => "(kb:picklay " + Lq(key) + " \"\\nChon layer " + label + ": \")", 
			_ => "(kb:pickblk " + Lq(key) + ")", 
		};
	}

	private static void SetupText(StackPanel p, string label, string key, string hint)
	{
		Grid grid = new Grid();
		grid.ColumnDefinitions.Add(new ColumnDefinition());
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = GridLength.Auto
		});
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = RegGet(key),
			Padding = new Thickness(4.0),
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			Margin = new Thickness(2.0, 2.0, 6.0, 2.0)
		};
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = "LƯU";
		button.Background = panel;
		button.Foreground = teal;
		button.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		button.Padding = new Thickness(10.0, 4.0, 10.0, 4.0);
		button.Cursor = System.Windows.Input.Cursors.Hand;
		System.Windows.Controls.Button button2 = button;
		button2.Click += (object s, RoutedEventArgs e) =>
		{
			RegSet(key, tb.Text.Trim());
			status.Text = "Đã lưu: " + label + ((tb.Text.Trim() == "") ? " (để trống = tự nhận)." : ".");
		};
		Grid.SetColumn(button2, 1);
		grid.Children.Add(tb);
		grid.Children.Add(button2);
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(T(label, 12.0, System.Windows.Media.Brushes.White, bold: true));
		stackPanel.Children.Add(T(hint, 10.0, muted, bold: false));
		stackPanel.Children.Add(grid);
		p.Children.Add(Card(stackPanel));
	}

	private static void SetupDistance(StackPanel p, string label, string key, string unitKey, string hint)
	{
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(T(label, 12.0, System.Windows.Media.Brushes.White, bold: true));
		stackPanel.Children.Add(T(hint, 10.0, muted, bold: false));
		System.Windows.Controls.TextBox textBox = new System.Windows.Controls.TextBox
		{
			Text = RegGet(key),
			Padding = new Thickness(4.0),
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			Width = 120.0,
			Margin = new Thickness(2.0, 4.0, 5.0, 2.0)
		};
		System.Windows.Controls.ComboBox comboBox = new System.Windows.Controls.ComboBox
		{
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			Width = 70.0,
			Margin = new Thickness(2.0, 4.0, 5.0, 2.0)
		};
		foreach (string unit in new string[3] { "mm", "cm", "m" }) comboBox.Items.Add(unit);
		string currentUnit = RegOr(unitKey, "mm");
		comboBox.SelectedItem = new string[3] { "mm", "cm", "m" }.Contains(currentUnit) ? currentUnit : "mm";
		System.Windows.Controls.Button button = Action("LƯU");
		button.Click += (object s, RoutedEventArgs e) =>
		{
			string raw = (textBox.Text ?? "").Trim().Replace(',', '.');
			if (raw.Length == 0)
			{
				RegSet(key, "");
				RegSet(unitKey, "");
				status.Text = "Đã xóa khai báo: " + label + ".";
				return;
			}
			double value;
			if (!double.TryParse(raw, NumberStyles.Number, CultureInfo.InvariantCulture, out value) || value < 0.0)
			{
				System.Windows.MessageBox.Show(label + " phải là số không âm; để trống nếu chưa khai báo.", "PCKHAIBAO");
				return;
			}
			string normalized = value.ToString("0.####", CultureInfo.InvariantCulture);
			RegSet(key, normalized);
			RegSet(unitKey, comboBox.SelectedItem == null ? "mm" : comboBox.SelectedItem.ToString());
			textBox.Text = normalized;
			status.Text = "Đã lưu: " + label + " = " + normalized + " " + comboBox.SelectedItem + ".";
		};
		StackPanel row = new StackPanel { Orientation = System.Windows.Controls.Orientation.Horizontal };
		row.Children.Add(textBox);
		row.Children.Add(comboBox);
		row.Children.Add(button);
		stackPanel.Children.Add(row);
		p.Children.Add(Card(stackPanel));
	}

	private static void SetupToggle(StackPanel p, string label, string key, string hint)
	{
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(T(hint, 10.0, muted, bold: false));
		System.Windows.Controls.CheckBox checkBox = new System.Windows.Controls.CheckBox();
		checkBox.Content = T(label, 12.0, System.Windows.Media.Brushes.White, bold: true);
		checkBox.IsChecked = RegGet(key) == "1";
		checkBox.Foreground = System.Windows.Media.Brushes.White;
		System.Windows.Controls.CheckBox checkBox2 = checkBox;
		checkBox2.Checked += (object s, RoutedEventArgs e) =>
		{
			RegSet(key, "1");
			status.Text = "Đã bật: " + label;
		};
		checkBox2.Unchecked += (object s, RoutedEventArgs e) =>
		{
			RegSet(key, "0");
			status.Text = "Đã tắt: " + label;
		};
		stackPanel.Children.Insert(0, checkBox2);
		p.Children.Add(Card(stackPanel));
	}

	private static void SetupWallGap(StackPanel p)
	{
		DimSection dimSection = DimGroup("NHẬN DIỆN KHE TƯỜNG", startOpen: true);
		System.Windows.Controls.CheckBox checkBox = new System.Windows.Controls.CheckBox
		{
			Content = T("Coi khe tường là một bước tường (hai phía thành hai khu riêng)", 12.0, System.Windows.Media.Brushes.White, bold: true),
			IsChecked = RegGet("GapOn") != "0",
			Foreground = System.Windows.Media.Brushes.White
		};
		checkBox.Checked += (object s, RoutedEventArgs e) =>
		{
			RegSet("GapOn", "1");
			status.Text = "Đã bật nhận diện khe tường.";
		};
		checkBox.Unchecked += (object s, RoutedEventArgs e) =>
		{
			RegSet("GapOn", "0");
			status.Text = "Đã tắt nhận diện khe tường.";
		};
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(checkBox);
		stackPanel.Children.Add(T("Khe nhỏ hơn hoặc bằng ngưỡng được tính như một bước tường. Mặc định: bật, 200 mm.", 10.0, muted, bold: false));
		System.Windows.Controls.TextBox textBox = new System.Windows.Controls.TextBox
		{
			Text = RegOr("GapMm", "200"),
			Padding = new Thickness(4.0),
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			Margin = new Thickness(2.0, 5.0, 6.0, 2.0),
			Width = 120.0,
			HorizontalAlignment = System.Windows.HorizontalAlignment.Left
		};
		System.Windows.Controls.Button button = Action("LƯU NGƯỠNG (mm)");
		button.Click += (object s, RoutedEventArgs e) =>
		{
			string raw = (textBox.Text ?? "").Trim().Replace(',', '.');
			double value;
			if (!double.TryParse(raw, NumberStyles.Number, CultureInfo.InvariantCulture, out value) || value <= 0.0)
			{
				System.Windows.MessageBox.Show("Ngưỡng khe tường phải là số lớn hơn 0 mm.", "PCKHAIBAO");
				return;
			}
			string normalized = value.ToString("0.####", CultureInfo.InvariantCulture);
			RegSet("GapMm", normalized);
			textBox.Text = normalized;
			status.Text = "Đã lưu ngưỡng khe tường: " + normalized + " mm.";
		};
		stackPanel.Children.Add(textBox);
		stackPanel.Children.Add(button);
		dimSection.Body.Children.Add(Card(stackPanel));
		p.Children.Add(dimSection.View);
	}

	private static void SetupPick(StackPanel p, string label, string key, string kind)
	{
		UIElement element = NavRow(label, (kind == "LM") ? "Chọn nhiều đối tượng (nhiều loại ống), Enter để xong" : "Chọn trên bản vẽ để lưu khai báo", () =>
		{
			if (EnsurePcPath())
			{
				Send(FireInit() + PickCmd(kind, key, label) + "(kb:load)(princ))");
			}
		});
		p.Children.Add(element);
	}

	private static System.Windows.Controls.Button SmallBtn(string t, System.Windows.Media.Brush fg)
	{
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = t;
		button.FontSize = 10.0;
		button.Padding = new Thickness(8.0, 4.0, 8.0, 4.0);
		button.Margin = new Thickness(3.0, 0.0, 0.0, 0.0);
		button.Background = panel;
		button.Foreground = fg;
		button.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		button.BorderThickness = new Thickness(1.0);
		button.Cursor = System.Windows.Input.Cursors.Hand;
		return button;
	}

	// *wr:pub* đã do pc:use (LoadPcModules) đặt theo loại; PubLisp luôn cùng giá trị với KindName() nên không xung đột.
	// Mọi chỗ dùng PubLisp() đều nằm SAU FireInit()/LoadPcModules() trong cùng chuỗi lệnh.
	private static string PubLisp()
	{
		return " *wr:pub* \"" + (pubMode ? "1" : "0") + "\"";
	}

	private static void RegisterRefresh(Action a)
	{
		refreshAction = a;
		refreshView = host.Content;
	}

	private static void RefreshIfShown()
	{
		try
		{
			if (refreshAction == null || host == null || !object.ReferenceEquals(host.Content, refreshView) || Keyboard.FocusedElement is System.Windows.Controls.TextBox)
			{
				return;
			}
			double num = 0.0;
			if (host.Content is Grid grid)
			{
				foreach (object child in grid.Children)
				{
					if (child is ScrollViewer scrollViewer)
					{
						num = scrollViewer.VerticalOffset;
					}
				}
			}
			refreshAction();
			if (!(host.Content is Grid grid2))
			{
				return;
			}
			foreach (object child2 in grid2.Children)
			{
				if (child2 is ScrollViewer scrollViewer2)
				{
					ScrollViewer keep = scrollViewer2;
					double o = num;
					host.Dispatcher.BeginInvoke(DispatcherPriority.Loaded, (Action)(() =>
					{
						keep.ScrollToVerticalOffset(o);
					}));
				}
			}
		}
		catch
		{
		}
	}

	private static void BuildingBar(StackPanel p, Action onChange, bool autoSel = true)
	{
		if (tableMode)
		{
			return;
		}
		DimSection dimSection = DimGroup("LOẠI HÌNH CÔNG TRÌNH", startOpen: true);
		System.Windows.Controls.WrapPanel row = new System.Windows.Controls.WrapPanel
		{
			Margin = new Thickness(0.0, 2.0, 0.0, 2.0)
		};
		string groupName = "bld" + bldSeq++;
		System.Windows.Controls.RadioButton rbFactory = new System.Windows.Controls.RadioButton
		{
			Content = "1. Nhà xưởng (F5)",
			IsChecked = (!pubMode && !bldKho),
			Foreground = System.Windows.Media.Brushes.White,
			Margin = new Thickness(2.0, 0.0, 16.0, 0.0),
			GroupName = groupName
		};
		System.Windows.Controls.RadioButton rbStore = new System.Windows.Controls.RadioButton
		{
			Content = "2. Nhà kho (F5)",
			IsChecked = (!pubMode && bldKho),
			Foreground = System.Windows.Media.Brushes.White,
			Margin = new Thickness(0.0, 0.0, 16.0, 0.0),
			GroupName = groupName
		};
		System.Windows.Controls.RadioButton rbPublic = new System.Windows.Controls.RadioButton
		{
			Content = "3. Nhà công cộng",
			IsChecked = pubMode,
			Foreground = System.Windows.Media.Brushes.White,
			GroupName = groupName
		};
		// Xưởng và kho dùng chung loại LISP "XUONG" (UI_pub = 0): đổi giữa hai loại này KHÔNG gọi pc:use. Chỉ đổi Xưởng/Kho <-> Công cộng mới gửi pc:use; UI_kho chỉ ghi nhớ lựa chọn hiển thị
		bool syncing = false;
		Action<bool, bool> setMode = (bool pub, bool kho) =>
		{
			if (syncing)
			{
				return;
			}
			bool kindChanged = pub != pubMode;
			pubMode = pub;
			bldKho = kho;
			RegSet("UI_pub", pub ? "1" : "0");
			RegSet("UI_kho", kho ? "1" : "0");
			if (kindChanged)
			{
				SyncKindNow();
			}
			if (onChange != null)
			{
				onChange();
			}
		};
		rbFactory.Checked += (object s, RoutedEventArgs e) =>
		{
			setMode(false, false);
		};
		rbStore.Checked += (object s, RoutedEventArgs e) =>
		{
			setMode(false, true);
		};
		rbPublic.Checked += (object s, RoutedEventArgs e) =>
		{
			setMode(true, false);
		};
		row.Children.Add(rbFactory);
		row.Children.Add(rbStore);
		row.Children.Add(rbPublic);
		// Chỉ các trang chữa cháy có Tự động / Chọn thủ công (khóa XKAuto). Tự động: làm mờ, bỏ tích và khóa 3 loại hình
		if (autoSel)
		{
			System.Windows.Controls.WrapPanel modeRow = new System.Windows.Controls.WrapPanel
			{
				Margin = new Thickness(0.0, 4.0, 0.0, 6.0)
			};
			string modeGroup = "xk" + bldSeq++;
			System.Windows.Controls.RadioButton rbAuto = new System.Windows.Controls.RadioButton
			{
				Content = "Tự động",
				Foreground = System.Windows.Media.Brushes.White,
				Margin = new Thickness(2.0, 0.0, 16.0, 0.0),
				GroupName = modeGroup,
				ToolTip = "Tự nhận diện xưởng / kho theo layer tường (đầu phun: xưởng 4 m, kho 3 m)"
			};
			System.Windows.Controls.RadioButton rbManual = new System.Windows.Controls.RadioButton
			{
				Content = "Chọn thủ công",
				Foreground = System.Windows.Media.Brushes.White,
				GroupName = modeGroup
			};
			Action<bool> showMode = (bool auto) =>
			{
				syncing = true;
				rbFactory.IsChecked = !auto && !pubMode && !bldKho;
				rbStore.IsChecked = !auto && !pubMode && bldKho;
				rbPublic.IsChecked = !auto && pubMode;
				row.IsEnabled = !auto;
				row.Opacity = (auto ? 0.4 : 1.0);
				syncing = false;
			};
			bool isAuto = !pubMode && RegGet("XKAuto") == "1";
			rbAuto.IsChecked = isAuto;
			rbManual.IsChecked = !isAuto;
			showMode(isAuto);
			rbAuto.Checked += (object s, RoutedEventArgs e) =>
			{
				RegSet("XKAuto", "1");
				bool wasPublic = pubMode;
				if (wasPublic)
				{
					setMode(false, bldKho);
				}
				showMode(true);
				if (!wasPublic && onChange != null)
				{
					onChange();
				}
			};
			rbManual.Checked += (object s, RoutedEventArgs e) =>
			{
				RegSet("XKAuto", "0");
				showMode(false);
				if (onChange != null)
				{
					onChange();
				}
			};
			modeRow.Children.Add(rbAuto);
			modeRow.Children.Add(rbManual);
			dimSection.Body.Children.Add(modeRow);
		}
		dimSection.Body.Children.Add(row);
		p.Children.Add(dimSection.View);
	}

	private static List<string> DimStyleNames()
	{
		//IL_003a: Unknown result type (might be due to invalid IL or missing references)
		//IL_0045: Unknown result type (might be due to invalid IL or missing references)
		//IL_004b: Expected Obj, but got Unknown
		//IL_0057: Unknown result type (might be due to invalid IL or missing references)
		//IL_005c: Unknown result type (might be due to invalid IL or missing references)
		//IL_005f: Unknown result type (might be due to invalid IL or missing references)
		//IL_0067: Unknown result type (might be due to invalid IL or missing references)
		//IL_006e: Expected Obj, but got Unknown
		List<string> list = new List<string>();
		try
		{
			Document mdiActiveDocument = Application.DocumentManager.MdiActiveDocument;
			if ((DisposableWrapper)(object)mdiActiveDocument == (DisposableWrapper)null)
			{
				return list;
			}
			OpenCloseTransaction val = mdiActiveDocument.Database.TransactionManager.StartOpenCloseTransaction();
			try
			{
				DimStyleTable val2 = (DimStyleTable)((Transaction)val).GetObject(mdiActiveDocument.Database.DimStyleTableId, (OpenMode)0);
				SymbolTableEnumerator enumerator = ((SymbolTable)val2).GetEnumerator();
				try
				{
					while (enumerator.MoveNext())
					{
						ObjectId current = enumerator.Current;
						DimStyleTableRecord val3 = (DimStyleTableRecord)((Transaction)val).GetObject(current, (OpenMode)0);
						list.Add(((SymbolTableRecord)val3).Name);
					}
				}
				finally
				{
					((IDisposable)enumerator)?.Dispose();
				}
			}
			finally
			{
				((IDisposable)val)?.Dispose();
			}
		}
		catch
		{
		}
		list.Sort(StringComparer.OrdinalIgnoreCase);
		return list;
	}

	private static void PickDimStyle(string key, string label, string cur)
	{
		List<string> list = DimStyleNames();
		System.Windows.Window w = new System.Windows.Window
		{
			Title = "PC Tool",
			Width = 400.0,
			SizeToContent = SizeToContent.Height,
			WindowStartupLocation = WindowStartupLocation.CenterScreen,
			Background = bg,
			ResizeMode = ResizeMode.NoResize,
			FontFamily = new System.Windows.Media.FontFamily("Segoe UI")
		};
		try
		{
			if (window != null && window.IsVisible)
			{
				w.Owner = window;
			}
		}
		catch
		{
		}
		StackPanel stackPanel = new StackPanel();
		stackPanel.Margin = new Thickness(12.0);
		StackPanel stackPanel2 = stackPanel;
		stackPanel2.Children.Add(T(label + " (tạo bằng DIMSTYLE trước, rồi chọn ở đây):", 11.0, System.Windows.Media.Brushes.White, bold: false));
		List<string> list2 = new List<string>();
		list2.Add("(hiện hành)");
		list2.AddRange(list);
		System.Windows.Controls.ComboBox cb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = list2,
			Margin = new Thickness(2.0, 4.0, 2.0, 8.0)
		};
		int num = ((!string.IsNullOrEmpty(cur) && !(cur == "(hiện hành)")) ? list2.FindIndex((string x) => string.Equals(x, cur, StringComparison.OrdinalIgnoreCase)) : 0);
		cb.SelectedIndex = ((num >= 0) ? num : 0);
		stackPanel2.Children.Add(cb);
		if (list.Count == 0)
		{
			stackPanel2.Children.Add(T("Không đọc được danh sách kiểu dim từ bản vẽ; chỉ có thể chọn (hiện hành).", 10.0, muted, bold: false));
		}
		StackPanel stackPanel3 = new StackPanel();
		stackPanel3.Orientation = System.Windows.Controls.Orientation.Horizontal;
		stackPanel3.HorizontalAlignment = System.Windows.HorizontalAlignment.Right;
		StackPanel stackPanel4 = stackPanel3;
		System.Windows.Controls.Button button = Action("LƯU");
		button.Margin = new Thickness(0.0, 0.0, 6.0, 0.0);
		button.Click += (object s, RoutedEventArgs e) =>
		{
			RegSet(key, (cb.SelectedIndex <= 0) ? "" : Convert.ToString(cb.SelectedItem));
			w.Close();
		};
		System.Windows.Controls.Button button2 = new System.Windows.Controls.Button();
		button2.Content = "HỦY";
		button2.Padding = new Thickness(11.0, 8.0, 11.0, 8.0);
		System.Windows.Controls.Button button3 = button2;
		button3.Click += (object s, RoutedEventArgs e) =>
		{
			w.Close();
		};
		stackPanel4.Children.Add(button);
		stackPanel4.Children.Add(button3);
		stackPanel2.Children.Add(stackPanel4);
		w.Content = stackPanel2;
		w.ShowDialog();
	}

	private static void SetupRow(StackPanel p, string label, string key, string kind, string hint)
	{
		string val = RegGet(key);
		bool flag = !string.IsNullOrWhiteSpace(val);
		Grid grid = new Grid();
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(1.0, GridUnitType.Star)
		});
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = GridLength.Auto
		});
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(T(label, 12.0, System.Windows.Media.Brushes.White, bold: true));
		string x;
		if (flag)
		{
			x = ((kind == "BL" || kind == "LM") ? val.Replace("|", ", ") : val);
		}
		else
		{
			x = ((kind == "DS") ? "(hiện hành)" : "(chưa khai báo)");
		}
		stackPanel.Children.Add(T(x, 10.0, (flag || kind == "DS") ? teal : red, bold: false));
		if (!string.IsNullOrEmpty(hint))
		{
			stackPanel.Children.Add(T(hint, 9.0, muted, bold: false));
		}
		StackPanel stackPanel2 = new StackPanel();
		stackPanel2.Orientation = System.Windows.Controls.Orientation.Horizontal;
		stackPanel2.VerticalAlignment = VerticalAlignment.Center;
		StackPanel stackPanel3 = stackPanel2;
		System.Windows.Controls.Button button = SmallBtn(flag ? "ĐỔI" : "CHỌN", teal);
		button.Click += (object s, RoutedEventArgs e) =>
		{
			if (kind == "DS")
			{
				PickDimStyle(key, label, val);
				if (refreshAction != null)
				{
					refreshAction();
				}
			}
			else if (EnsurePcPath())
			{
				Send(FireInit() + PickCmd(kind, key, label) + "(kb:load)(princ))");
				status.Text = "Chọn trong AutoCAD; quay lại cửa sổ này sẽ tự làm mới.";
			}
		};
		stackPanel3.Children.Add(button);
		if (flag)
		{
			System.Windows.Controls.Button button2 = SmallBtn("BỎ", red);
			button2.Click += (object s, RoutedEventArgs e) =>
			{
				RegSet(key, "");
				SyncLisp(kind);
				if (refreshAction != null)
				{
					refreshAction();
				}
			};
			stackPanel3.Children.Add(button2);
		}
		Grid.SetColumn(stackPanel3, 1);
		grid.Children.Add(stackPanel);
		grid.Children.Add(stackPanel3);
		p.Children.Add(Card(grid));
	}

	private static string ExStr(string v, string k)
	{
		if (!fireFields.ContainsKey(k))
		{
			return "";
		}
		return " " + v + " " + Lq(Fv(k));
	}

	private static string ExFlag(string v, string k)
	{
		if (!fireFields.ContainsKey(k))
		{
			return "";
		}
		return " " + v + " \"" + (Fb(k) ? "1" : "0") + "\"";
	}

	private static void RunPcXsec()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("PCXSEC chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho ở thanh chọn loại công trình (trang thiết kế A / B / C) rồi chạy lại.", "PC Tool");
			return;
		}
		RunNative("PCXSEC");
	}

	private static void RunNative(string cmd)
	{
		if (EnsurePcPath())
		{
			Send(FireInit() + "(c:" + cmd + ")(princ))");
		}
	}

	// ===================== THƯ VIỆN BLOCK (PC_ThuVien.dwg) =====================

	// Block không khai báo (tên cố định trong LISP) lấy từ file thư viện khi bản vẽ chưa có:

	// LISP tự nạp lúc chạy (xlib:need trong PC_Shared.lsp); giao diện dùng chung file + khóa registry BlkLib.

	private static readonly int[] LibDns = new int[5] { 25, 32, 40, 50, 65 };



	private static List<string> LibStdNames()

	{

		List<string> list = new List<string> { "MCONGCHINH", "MCDAUPHUN", "MCTYTREO" };

		foreach (int d in LibDns) list.Add("TE_DN" + d);

		foreach (int d in LibDns) list.Add("CO90_DN" + d);

		foreach (int a in LibDns)

		{

			foreach (int b in LibDns)

			{

				if (a > b) list.Add("CT_DN" + a + "x" + b);

			}

		}

		return list;

	}



	// PC_ThuVien.dwg cạnh PC_Shared.lsp (giống xlib:defpath bên LISP: *rb:dir* = thư mục PC_Shared.lsp)

	private static string LibDefaultPath()

	{

		string sp = !string.IsNullOrEmpty(pcSharedPath) ? pcSharedPath : bundledSharedPath;

		try

		{

			return System.IO.Path.Combine(System.IO.Path.GetDirectoryName(sp), "PC_ThuVien.dwg");

		}

		catch

		{

			return "";

		}

	}



	// File thư viện đang dùng ("" = không tìm thấy): registry BlkLib -> mặc định

	private static string LibPath()

	{

		string r = RegGet("BlkLib");

		if (!string.IsNullOrEmpty(r) && File.Exists(r)) return r;

		string d = LibDefaultPath();

		if (!string.IsNullOrEmpty(d) && File.Exists(d)) return d;

		return "";

	}



	// Tên block (bỏ block ẩn danh / layout / xref) trong file thư viện; null = không đọc được

	private static List<string> LibNames(string path)

	{

		if (string.IsNullOrEmpty(path) || !File.Exists(path)) return null;

		try

		{

			using (Database db = new Database(false, true))

			{

				db.ReadDwgFile(path, FileOpenMode.OpenForReadAndAllShare, true, "");

				List<string> list = new List<string>();

				using (Transaction tr = db.TransactionManager.StartTransaction())

				{

					BlockTable bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);

					foreach (ObjectId id in bt)

					{

						BlockTableRecord r = (BlockTableRecord)tr.GetObject(id, OpenMode.ForRead);

						if (r.IsLayout || r.IsAnonymous || r.IsFromExternalReference || r.IsDependent) continue;

						list.Add(r.Name);

					}

					tr.Commit();

				}

				list.Sort(StringComparer.OrdinalIgnoreCase);

				return list;

			}

		}

		catch

		{

			return null;

		}

	}



	// Chép định nghĩa các block còn thiếu từ thư viện vào dest (gọi trong LockDocument). Trả số block đã chép.

	private static int LibEnsure(Database dest, params string[] names)

	{

		string path = LibPath();

		if (path.Length == 0 || dest == null) return 0;

		try

		{

			List<string> need;

			using (Transaction tr = dest.TransactionManager.StartTransaction())

			{

				BlockTable bt = (BlockTable)tr.GetObject(dest.BlockTableId, OpenMode.ForRead);

				need = names.Where((string n) => !string.IsNullOrEmpty(n) && !bt.Has(n)).ToList();

				tr.Commit();

			}

			if (need.Count == 0) return 0;

			using (Database src = new Database(false, true))

			{

				src.ReadDwgFile(path, FileOpenMode.OpenForReadAndAllShare, true, "");

				ObjectIdCollection ids = new ObjectIdCollection();

				using (Transaction tr = src.TransactionManager.StartTransaction())

				{

					BlockTable bt = (BlockTable)tr.GetObject(src.BlockTableId, OpenMode.ForRead);

					foreach (string n in need)

					{

						if (bt.Has(n)) ids.Add(bt[n]);

					}

					tr.Commit();

				}

				if (ids.Count == 0) return 0;

				IdMapping map = new IdMapping();

				src.WblockCloneObjects(ids, dest.BlockTableId, map, DuplicateRecordCloning.Ignore, false);

				return ids.Count;

			}

		}

		catch

		{

			return 0;

		}

	}



	// Tên block đang có định nghĩa trong bản vẽ hiện hành (viết HOA)

	private static HashSet<string> DwgBlockNames()

	{

		HashSet<string> set = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

		try

		{

			Document doc = Application.DocumentManager.MdiActiveDocument;

			if (doc == null) return set;

			using (doc.LockDocument())

			using (Transaction tr = doc.Database.TransactionManager.StartTransaction())

			{

				BlockTable bt = (BlockTable)tr.GetObject(doc.Database.BlockTableId, OpenMode.ForRead);

				foreach (ObjectId id in bt)

				{

					BlockTableRecord r = (BlockTableRecord)tr.GetObject(id, OpenMode.ForRead);

					if (!r.IsLayout && !r.IsAnonymous) set.Add(r.Name);

				}

				tr.Commit();

			}

		}

		catch

		{

		}

		return set;

	}



	private static void LibChoose()

	{

		Microsoft.Win32.OpenFileDialog dlg = new Microsoft.Win32.OpenFileDialog();

		dlg.Title = "Chọn file thư viện block (PC_ThuVien.dwg)";

		dlg.Filter = "Bản vẽ AutoCAD (*.dwg)|*.dwg";

		dlg.CheckFileExists = true;

		string cur = LibPath();

		try

		{

			string dir = System.IO.Path.GetDirectoryName(cur.Length > 0 ? cur : LibDefaultPath());

			if (Directory.Exists(dir)) dlg.InitialDirectory = dir;

		}

		catch

		{

		}

		if (dlg.ShowDialog() == true)

		{

			// chọn đúng file mặc định -> để trống registry (đổi máy / đổi thư mục vẫn đúng)

			bool isDef = string.Equals(System.IO.Path.GetFullPath(dlg.FileName), System.IO.Path.GetFullPath(LibDefaultPath()), StringComparison.OrdinalIgnoreCase);

			RegSet("BlkLib", isDef ? "" : dlg.FileName);

			SetStatus("Thư viện block: " + dlg.FileName);

		}

		ShowLibrary();

	}



	private static void ShowLibrary()

	{

		StackPanel p = new StackPanel();

		string path = LibPath();

		string reg = RegGet("BlkLib");

		string def = LibDefaultPath();

		p.Children.Add(T("Các block không khai báo (ống chính, đầu phun, ty treo, tê, co, côn thu trên mặt cắt, block A ISO) được lấy từ file thư viện khi bản vẽ chưa có. Bản vẽ đang vẽ không cần chứa sẵn các block này; block đã có trong bản vẽ được giữ nguyên.", 11.0, muted, false));



		StackPanel info = new StackPanel();

		info.Children.Add(T("FILE ĐANG DÙNG", 10.0, muted, true));

		info.Children.Add(T(path.Length > 0 ? path : "Không tìm thấy file thư viện", 12.0, path.Length > 0 ? teal : warn, true));

		if (reg.Length > 0 && !File.Exists(reg))

		{

			info.Children.Add(T("File đã chọn không còn tồn tại: " + reg, 10.5, warn, false));

		}

		info.Children.Add(T("Mặc định: " + def + (File.Exists(def) ? "" : "  (chưa có)"), 10.5, muted, false));

		System.Windows.Controls.WrapPanel btns = new System.Windows.Controls.WrapPanel();

		btns.Margin = new Thickness(0.0, 4.0, 0.0, 2.0);

		System.Windows.Controls.Button bChoose = SmallBtn("Chọn file…", teal);

		bChoose.Click += (object s, RoutedEventArgs e) => { LibChoose(); };

		btns.Children.Add(bChoose);

		System.Windows.Controls.Button bDef = SmallBtn("Dùng mặc định", teal);

		bDef.Click += (object s, RoutedEventArgs e) =>

		{

			RegSet("BlkLib", "");

			SetStatus("Thư viện block: dùng PC_ThuVien.dwg cạnh file LISP.");

			ShowLibrary();

		};

		btns.Children.Add(bDef);

		if (path.Length > 0)

		{

			System.Windows.Controls.Button bOpen = SmallBtn("Mở thư mục", teal);

			bOpen.Click += (object s, RoutedEventArgs e) =>

			{

				try

				{

					System.Diagnostics.Process.Start("explorer.exe", "/select,\"" + path + "\"");

				}

				catch

				{

				}

			};

			btns.Children.Add(bOpen);

		}

		System.Windows.Controls.Button bRef = SmallBtn("Làm mới", muted);

		bRef.Click += (object s, RoutedEventArgs e) => { ShowLibrary(); };

		btns.Children.Add(bRef);

		info.Children.Add(btns);

		p.Children.Add(Card(info));



		DimSection act = DimGroup("THAO TÁC", startOpen: true);

		act.Body.Children.Add(NavRow("Tạo / bổ sung thư viện từ bản vẽ đang mở  (PCTVXUAT)", "Gom MCONGCHINH, MCDAUPHUN, MCTYTREO, TE_DN*, CO90_DN*, CT_DN*, block A ISO + block chọn thêm vào file thư viện", () =>

		{

			RunNative("PCTVXUAT");

		}));

		act.Body.Children.Add(NavRow("Nạp block từ thư viện vào bản vẽ  (PCTVNAP)", "Chuẩn / Tất cả / Cập nhật (định nghĩa lại block chưa dùng sau khi sửa thư viện)", () =>

		{

			RunNative("PCTVNAP");

		}));

		act.Body.Children.Add(NavRow("Kiểm tra thư viện trên dòng lệnh  (PCTVKTRA)", "In đường dẫn và tình trạng từng block chuẩn vào command line", () =>

		{

			RunNative("PCTVKTRA");

		}));

		p.Children.Add(act.View);



		// tình trạng từng block chuẩn: bản vẽ / thư viện / thiếu

		List<string> lib = LibNames(path) ?? new List<string>();

		HashSet<string> libSet = new HashSet<string>(lib, StringComparer.OrdinalIgnoreCase);

		HashSet<string> dwg = DwgBlockNames();

		List<string> std = LibStdNames();

		DimSection st = DimGroup("TÌNH TRẠNG BLOCK CHUẨN", startOpen: true);

		TextBlock legend = new TextBlock();

		legend.TextWrapping = TextWrapping.Wrap;

		legend.Margin = new Thickness(2.0, 3.0, 2.0, 6.0);

		legend.FontSize = 10.5;

		legend.Inlines.Add(new System.Windows.Documents.Run("■ có trong bản vẽ   ") { Foreground = teal });

		legend.Inlines.Add(new System.Windows.Documents.Run("■ lấy từ thư viện   ") { Foreground = System.Windows.Media.Brushes.White });

		legend.Inlines.Add(new System.Windows.Documents.Run("■ thiếu ở cả hai") { Foreground = warn });

		st.Body.Children.Add(legend);

		string[][] groups = new string[4][]

		{

			new string[2] { "Mặt cắt", "MC" },

			new string[2] { "Tê", "TE_" },

			new string[2] { "Co 90°", "CO90_" },

			new string[2] { "Côn thu", "CT_" }

		};

		int nMiss = 0;

		foreach (string[] g in groups)

		{

			TextBlock line = new TextBlock();

			line.TextWrapping = TextWrapping.Wrap;

			line.FontSize = 11.0;

			line.Margin = new Thickness(2.0, 2.0, 2.0, 2.0);

			line.Inlines.Add(new System.Windows.Documents.Run(g[0] + ":  ") { Foreground = muted, FontWeight = FontWeights.SemiBold });

			foreach (string n in std.Where((string x) => x.StartsWith(g[1], StringComparison.OrdinalIgnoreCase)))

			{

				System.Windows.Media.Brush b = dwg.Contains(n) ? teal : (libSet.Contains(n) ? System.Windows.Media.Brushes.White : warn);

				if (b == warn) nMiss++;

				line.Inlines.Add(new System.Windows.Documents.Run(n + "   ") { Foreground = b });

			}

			st.Body.Children.Add(line);

		}

		st.Body.Children.Add(T(nMiss == 0 ? "Đủ toàn bộ block chuẩn." : ("Thiếu " + nMiss + " block. Phụ kiện chỉ cần có các DN thực tế dùng; MCONGCHINH và MCDAUPHUN bắt buộc cho PCXSECSPK."), 10.5, nMiss == 0 ? teal : muted, false));

		List<string> others = lib.Where((string x) => !std.Contains(x, StringComparer.OrdinalIgnoreCase)).ToList();

		if (others.Count > 0)

		{

			st.Body.Children.Add(T("Block khác trong thư viện (" + others.Count + "): " + string.Join(", ", others.ToArray()), 10.5, muted, false));

		}

		p.Children.Add(st.View);

		host.Content = PageB("THƯ VIỆN BLOCK · PC_ThuVien.dwg", p, () =>

		{

			ShowSetup();

		}, "‹  KHAI BÁO / THIẾT LẬP");

	}



	private static void ShowTools()
	{
		StackPanel stackPanel = new StackPanel();
		DimSection dimSection = DimGroup("A  LỆNH PHỤ", startOpen: true);
		dimSection.Body.Children.Add(NavRow("Báo cáo khai báo còn thiếu", "Chỉ liệt kê mục chưa khai báo hoặc không tìm thấy", () =>
		{
			ShowDeclarationReport();
		}));
		dimSection.Body.Children.Add(NavRow("Khai báo theo từng nhóm (PCKHAIBAO)", "5 nhóm: layer kiến trúc, chữa cháy, báo cháy, exit / sự cố, kiểu DIM", () =>
		{
			ShowSetup();
		}));
		dimSection.Body.Children.Add(NavRow("Kiểm tra khai báo trên dòng lệnh  (PCKTRA)", "In kết quả kiểm tra block/layer vào command line", () =>
		{
			RunNative("PCKTRA");
		}));
		dimSection.Body.Children.Add(NavRow("Thư viện block  (PC_ThuVien.dwg)", "Chọn file, kiểm tra, nạp block, tạo thư viện từ bản vẽ đang mở (PCTHUVIEN / PCTVKTRA / PCTVNAP / PCTVXUAT)", () =>
		{
			ShowLibrary();
		}));
		dimSection.Body.Children.Add(NavRow("Vẽ mặt cắt sơ bộ nhà xưởng / kho  (PCXSEC)", "Nhập chiều cao diềm mái + đỉnh, quét mặt bằng, đặt mặt cắt · chỉ dùng cho nhà xưởng / kho", () =>
		{
			RunPcXsec();
		}));
		dimSection.Body.Children.Add(NavRow("Mặt cắt bố trí ống chính + đầu phun  (PCXSECSPK)", "Khung mặt cắt + block ống chính + đầu phun mặt bằng · chỉ dùng cho nhà xưởng / kho", () =>
		{
			RunXuongCmd("PCXSECSPK");
		}));
		dimSection.Body.Children.Add(NavRow("Gian phòng có trần trên mặt cắt đã vẽ  (PCXSECROOM)", "Vẽ bổ sung đường trần + vách phòng vào mặt cắt đã vẽ · chỉ dùng cho nhà xưởng / kho", () =>
		{
			ShowSectionRoomSettings();
		}));
		dimSection.Body.Children.Add(NavRow("Thông số đầu phun trên mặt cắt  (PCXSETSPK)", "Khoảng cách đầu phun → mái, chiều cao nhánh DN25 · chỉ dùng cho nhà xưởng / kho", () =>
		{
			RunXuongCmd("PCXSETSPK");
		}));
		dimSection.Body.Children.Add(NavRow("Vẽ sơ đồ nguyên lý chữa cháy  (SPISO)", "Quét ống + đầu phun trên mặt bằng → sơ đồ nguyên lý: ống chính ngang, ống nhánh dốc, đầu cuối trong nóc gió nối dài · chỉ dùng cho nhà xưởng / kho", () =>
		{
			ShowIsoSettings();
		}));
		dimSection.Body.Children.Add(NavRow("Xóa bản sao tạm trong block  (PCNESTCLEAN)", "Dọn polyline tạm do PC tạo khi đọc layer nằm trong block", () =>
		{
			RunNative("PCNESTCLEAN");
		}));
		dimSection.Body.Children.Add(NavRow("Bật / tắt in call stack khi lỗi  (PCDEBUG)", "Dùng khi cần gửi lỗi LISP để dò", () =>
		{
			RunNative("PCDEBUG");
		}));
		dimSection.Body.Children.Add(NavRow("Thử block beam  (RAIBEAMTEST)", "Chọn 1 block beam, in thông số động, thử đổi Distance", () =>
		{
			RunNative("RAIBEAMTEST");
		}));
		dimSection.Body.Children.Add(NavRow("Chẩn đoán thông số LẬT đèn exit  (PCEXFLIP)", "In thông số động của block exit mũi tên / 2 mũi tên", () =>
		{
			RunNative("PCEXFLIP");
		}));
		dimSection.Body.Children.Add(NavRow("Tỷ lệ bản vẽ nhanh  (PCTYLE)", "Hỏi tỷ lệ trên dòng lệnh; hoặc dùng mục Khai báo > Tỷ lệ", () =>
		{
			RunNative("PCTYLE");
		}));
		stackPanel.Children.Add(dimSection.View);
		DimSection dimSection2 = DimGroup("B  CÁC LỆNH GỐC (LISP / DLL)", startOpen: true);
		string[][] array = new string[13][]
		{
			new string[2] { "PCKHAIBAO", "Khai báo layer / block" },
			new string[2] { "PCTHUVIEN", "Chọn file thư viện block (dòng lệnh)" },
			new string[2] { "PCTVXUAT", "Tạo / bổ sung file thư viện block" },
			new string[2] { "PCCC", "Hệ thống chữa cháy" },
			new string[2] { "PCBC", "Hệ thống báo cháy" },
			new string[2] { "PCEX", "Đèn exit / sự cố" },
			new string[2] { "PCDIM", "Dim khoảng cách" },
			new string[2] { "PCXSEC", "Mặt cắt sơ bộ nhà xưởng / kho" },
			new string[2] { "PCXSECSPK", "Mặt cắt ống chính + đầu phun" },
			new string[2] { "PCXSETSPK", "Thông số đầu phun trên mặt cắt" },
			new string[2] { "PCXSECROOM", "Gian phòng có trần trên mặt cắt" },
			new string[2] { "SPISO", "Vẽ sơ đồ nguyên lý chữa cháy" },
			new string[2] { "SPISOSET", "Thông số sơ đồ nguyên lý chữa cháy" }
		};
		foreach (string[] array2 in array)
		{
			string cmd = array2[0];
			dimSection2.Body.Children.Add(NavRow(cmd, array2[1], () =>
			{
				if (cmd == "PCXSEC")
				{
					RunPcXsec();
					return;
				}
				if (cmd.StartsWith("PCXS") || cmd.StartsWith("SPISO"))
				{
					RunXuongCmd(cmd);
					return;
				}
				RunNative(cmd);
			}));
		}
		stackPanel.Children.Add(dimSection2.View);
		host.Content = Page("E  CÔNG CỤ KHÁC", stackPanel);
	}

	private static void ShowSetup()
	{
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(NavRow("XEM DANH MỤC BLOCK / LAYER", "Xem tên đã khai báo và trạng thái trong bản vẽ", () =>
		{
			ShowDeclarationCatalog();
		}));
		stackPanel.Children.Add(NavRow("KIỂM TRA KHAI BÁO", "Chỉ liệt kê mục còn thiếu hoặc không tìm thấy", () =>
		{
			ShowDeclarationReport();
		}));
		DimSection dimSection = DimGroup("KHAI BÁO (giống hộp thoại PCKHAIBAO)", startOpen: true);
		dimSection.Body.Children.Add(NavRow("1  Layer kiến trúc", "Tường bao, tường hành lang, nhọn, dầm, đỉnh mái, cửa thoát nạn, trụ, đường thoát nạn, cửa/tường phòng", () =>
		{
			ShowSetupPage("arch");
		}));
		dimSection.Body.Children.Add(NavRow("2  Hệ thống chữa cháy", "Ống chính (nhiều layer), đầu phun hướng lên / xuống, tủ vách tường, bình chữa cháy", () =>
		{
			ShowSetupPage("sprinkler");
		}));
		dimSection.Body.Children.Add(NavRow("3  Hệ thống báo cháy", "Dây báo, đầu báo khói/nhiệt/beam, cụm chuông-đèn-nút ấn, hộp kỹ thuật, điện trở cuối kênh, ghi chú", () =>
		{
			ShowSetupPage("fire");
		}));
		dimSection.Body.Children.Add(NavRow("4  Đèn exit / sự cố", "Dây exit, dây sự cố, block exit lối thoát / mũi tên / 2 mũi tên, block sự cố", () =>
		{
			ShowSetupPage("exit");
		}));
		dimSection.Body.Children.Add(NavRow("5  Kiểu DIM", "Kiểu dim cho đầu phun / đầu báo / beam / exit và cho nút ấn", () =>
		{
			ShowSetupPage("dim");
		}));
		stackPanel.Children.Add(dimSection.View);
		stackPanel.Children.Add(NavRow("Thư viện block  (PC_ThuVien.dwg)", "Block mặt cắt / phụ kiện / block A ISO lấy từ file thư viện, không cần có sẵn trong bản vẽ", () =>
		{
			ShowLibrary();
		}));
		stackPanel.Children.Add(NavRow("Tỷ lệ bản vẽ  (PCTYLE)", "Scale block = mẫu số tỷ lệ; để trống = giữ nguyên", () =>
		{
			ShowSetupPage("scale");
		}));
		stackPanel.Children.Add(NavRow("Kiểm tra khai báo trên dòng lệnh  (PCKTRA)", "In kết quả kiểm tra block/layer vào command line AutoCAD", () =>
		{
			RunNative("PCKTRA");
		}));
		stackPanel.Children.Add(NavRow("Xóa bản sao tạm trong block  (PCNESTCLEAN)", "Dọn polyline tạm do PC tạo khi đọc layer nằm trong block", () =>
		{
			RunNative("PCNESTCLEAN");
		}));
		host.Content = Page("KHAI BÁO / THIẾT LẬP", stackPanel);
	}

	public static void OpenSetup()
	{
		ShowSetup();
	}

	public static void OpenDim()
	{
		ShowDim();
	}

	public static void OpenSectionSettings()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("PCXSECSPK chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho rồi mở lại.", "PC Tool");
			return;
		}
		ShowSectionSettings();
	}

	public static void OpenSectionBasicSettings()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("PCXSEC chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho rồi mở lại.", "PC Tool");
			return;
		}
		ShowSectionBasicSettings();
	}

	public static void OpenSectionSprinklerSettings()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("PCXSETSPK chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho rồi mở lại.", "PC Tool");
			return;
		}
		ShowSectionSprinklerSettings();
	}

	public static void OpenSectionDimSettings()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("PCXSECDIM chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho rồi mở lại.", "PC Tool");
			return;
		}
		ShowSectionDimSettings();
	}

	public static void OpenBeamSettings()
	{
		ShowFireSettings("beam");
	}

	private static List<DeclarationRow> DeclarationDefinitions()
	{
		List<DeclarationRow> list = new List<DeclarationRow>();
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Tường bao",
			Key = "Wall",
			Kind = "L",
			Required = pubMode || RegGet("XKAuto") != "1"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Tường hành lang",
			Key = "HallWall",
			Kind = "L"
		});
		if (!pubMode)
		{
			list.Add(new DeclarationRow
			{
				Group = "Layer",
				Label = "Tường khu vực xưởng",
				Key = "XuongWall",
				Kind = "L"
			});
			list.Add(new DeclarationRow
			{
				Group = "Layer",
				Label = "Tường khu vực kho",
				Key = "KhoWall",
				Kind = "L"
			});
		}
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Nhọn mái",
			Key = "Ridge",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Dầm",
			Key = "Beam",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Đỉnh mái",
			Key = "Apex",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Cửa thoát nạn",
			Key = "Door",
			Kind = "L",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Trụ",
			Key = "Col",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Đường thoát nạn (đèn exit mũi tên)",
			Key = "ExitPath",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Cửa phòng",
			Key = "RoomDoor",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Tường phòng",
			Key = "RoomWall",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Ống chính (nhiều layer)",
			Key = "Main",
			Kind = "LM"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Dây báo cháy",
			Key = "WLay",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Dây exit",
			Key = "ExWire",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Layer",
			Label = "Dây đèn sự cố",
			Key = "EmWire",
			Kind = "L"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đầu phun hướng lên",
			Key = "BlkUp",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đầu phun hướng xuống",
			Key = "BlkDn",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Tủ vách tường đơn",
			Key = "CabS",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Tủ vách tường đôi",
			Key = "CabD",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Bình chữa cháy",
			Key = "ExtBlk",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đầu báo khói",
			Key = "DBlk",
			Kind = "B",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đầu báo nhiệt",
			Key = "HBlk",
			Kind = "B",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đầu báo beam",
			Key = "BmBlk",
			Kind = "B",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Cụm chuông / đèn / nút ấn",
			Key = "DrBlks",
			Kind = "BL",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Thiết bị bổ sung dọc tường",
			Key = "DrSup",
			Kind = "BL"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Thiết bị ngoài cửa",
			Key = "DrOut",
			Kind = "BL"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Nút ấn dùng cho dây",
			Key = "PbBlks",
			Kind = "BL",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đèn báo phòng",
			Key = "RoomLamp",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Hộp kỹ thuật",
			Key = "TechBlk",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Điện trở cuối kênh",
			Key = "EolBlk",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Block ghi chú",
			Key = "NoteBlk",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đèn exit lối thoát",
			Key = "ExBlk",
			Kind = "B",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đèn exit mũi tên",
			Key = "ExArr",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đèn exit 2 mũi tên",
			Key = "Ex2Arr",
			Kind = "B"
		});
		list.Add(new DeclarationRow
		{
			Group = "Block",
			Label = "Đèn sự cố",
			Key = "EmBlk",
			Kind = "B",
			Required = true
		});
		list.Add(new DeclarationRow
		{
			Group = "Thuộc tính",
			Label = "Tên thông số k/c của block beam",
			Key = "BmProp",
			Kind = "T"
		});
		list.Add(new DeclarationRow
		{
			Group = "Thuộc tính",
			Label = "Tên att diện tích (m²) block ghi chú",
			Key = "NoteM2",
			Kind = "T"
		});
		list.Add(new DeclarationRow
		{
			Group = "Thuộc tính",
			Label = "Tên att vùng báo cháy block ghi chú",
			Key = "NoteZn",
			Kind = "T"
		});
		list.Add(new DeclarationRow
		{
			Group = "Thuộc tính",
			Label = "Ghi kèm \"m²\" sau diện tích",
			Key = "NoteUnit",
			Kind = "TG"
		});
		list.Add(new DeclarationRow
		{
			Group = "Thuộc tính",
			Label = "Kiểu DIM đầu phun / đầu báo / beam / exit",
			Key = "DimAuto",
			Kind = "DS"
		});
		list.Add(new DeclarationRow
		{
			Group = "Thuộc tính",
			Label = "Kiểu DIM nút ấn",
			Key = "DimBtn",
			Kind = "DS"
		});
		return list;
	}

	private static List<DeclarationRow> ReadDeclarationRows()
	{
		//IL_003c: Unknown result type (might be due to invalid IL or missing references)
		//IL_0047: Unknown result type (might be due to invalid IL or missing references)
		//IL_004d: Expected Obj, but got Unknown
		//IL_0055: Unknown result type (might be due to invalid IL or missing references)
		//IL_0060: Unknown result type (might be due to invalid IL or missing references)
		//IL_0066: Expected Obj, but got Unknown
		List<DeclarationRow> list = DeclarationDefinitions();
		Transaction val = null;
		LayerTable lt = null;
		BlockTable bt = null;
		try
		{
			Document mdiActiveDocument = Application.DocumentManager.MdiActiveDocument;
			if ((DisposableWrapper)(object)mdiActiveDocument != (DisposableWrapper)null)
			{
				val = (Transaction)(object)mdiActiveDocument.Database.TransactionManager.StartOpenCloseTransaction();
				lt = (LayerTable)val.GetObject(mdiActiveDocument.Database.LayerTableId, (OpenMode)0);
				bt = (BlockTable)val.GetObject(mdiActiveDocument.Database.BlockTableId, (OpenMode)0);
			}
		}
		catch
		{
			lt = null;
			bt = null;
		}
		foreach (DeclarationRow item in list)
		{
			string text = RegGet(item.Key);
			item.Declared = !string.IsNullOrWhiteSpace(text);
			if (item.Kind == "TG")
			{
				item.Declared = true;
				item.Value = ((text == "1") ? "Bật" : "Tắt");
				item.Valid = true;
				item.Status = "TÙY CHỌN";
				continue;
			}
			if (item.Kind == "DS")
			{
				item.Value = (item.Declared ? text : "(hiện hành)");
				item.Valid = true;
				item.Status = (item.Declared ? "ĐÃ CHỌN" : "KIỂU HIỆN HÀNH");
				continue;
			}
			if (item.Kind == "T")
			{
				item.Value = (item.Declared ? text : "(tự nhận diện)");
				item.Valid = true;
				item.Status = (item.Declared ? "ĐÃ NHẬP TAY" : "TỰ NHẬN DIỆN");
				continue;
			}
			item.Value = (item.Declared ? text : "(chưa khai báo)");
			if (!item.Declared)
			{
				item.Status = (item.Required ? "CHƯA KHAI BÁO · BẮT BUỘC" : "CHƯA KHAI BÁO · TÙY CHỌN");
				item.Valid = false;
				continue;
			}
			int num = ((!(item.Kind == "BL") && !(item.Kind == "LM")) ? 1 : text.Split(new char[1] { '|' }, StringSplitOptions.RemoveEmptyEntries).Length);
			ref string reference = ref item.Status;
			string text2;
			if (item.Kind == "BL")
			{
				text2 = " · " + num + " BLOCK";
			}
			else
			{
				text2 = ((item.Kind == "LM") ? (" · " + num + " LAYER") : "");
			}
			reference = "ĐÃ KHAI BÁO" + text2;
			item.Valid = true;
			if (MissingInDwg(item.Kind, text, lt, bt).Length > 0)
			{
				item.Status += " · KHÔNG THẤY TRONG BẢN VẼ";
				item.Valid = false;
			}
		}
		DeclarationRow declarationRow = list.First((DeclarationRow x) => x.Key == "BlkUp");
		DeclarationRow declarationRow2 = list.First((DeclarationRow x) => x.Key == "BlkDn");
		if (!declarationRow.Declared && !declarationRow2.Declared)
		{
			declarationRow.Status = "CHƯA KHAI BÁO · CẦN ÍT NHẤT 1 LOẠI";
			declarationRow2.Status = "CHƯA KHAI BÁO · CẦN ÍT NHẤT 1 LOẠI";
		}
		try
		{
			if ((DisposableWrapper)(object)val != (DisposableWrapper)null)
			{
				((DisposableWrapper)val).Dispose();
			}
		}
		catch
		{
		}
		return list;
	}

	private static string MissingInDwg(string kind, string value, LayerTable lt, BlockTable bt)
	{
		if (string.IsNullOrEmpty(value))
		{
			return "";
		}
		try
		{
			List<string> list = new List<string>();
			bool flag = kind == "L" || kind == "LM";
			if (flag ? ((DisposableWrapper)(object)lt == (DisposableWrapper)null) : ((DisposableWrapper)(object)bt == (DisposableWrapper)null))
			{
				return "";
			}
			string[] array = value.Split(new char[1] { '|' }, StringSplitOptions.RemoveEmptyEntries);
			foreach (string text in array)
			{
				string text2 = text.Trim();
				if (text2.Length != 0 && (flag ? (!((SymbolTable)lt).Has(text2)) : (!((SymbolTable)bt).Has(text2))))
				{
					list.Add(text2);
				}
			}
			return string.Join(", ", list.ToArray());
		}
		catch
		{
			return "";
		}
	}

	private static void SyncLisp(string kind)
	{
		if ((!(kind != "L") || !(kind != "LM")) && (MissingLisp(pcSharedPath).Count == 0 || MissingLisp(bundledSharedPath).Count == 0) && EnsurePcPath())
		{
			Send(FireInit() + "(princ))");
		}
	}

	private static string DeclSig()
	{
		if (sigKeys == null)
		{
			List<string> list = (from r in DeclarationDefinitions()
				select r.Key).ToList();
			list.Add("SpkType");
			// khóa xưởng/kho luôn được theo dõi, kể cả khi danh sách được lập lúc đang ở nhà công cộng
			sigKeys = list.Concat(new string[2] { "XuongWall", "KhoWall" }).Distinct().ToArray();
		}
		string[] array = new string[sigKeys.Length];
		for (int num = 0; num < array.Length; num++)
		{
			array[num] = RegGet(sigKeys[num]);
		}
		return string.Join("\u0001", array);
	}

	private static void StartSync()
	{
		if (syncTimer != null)
		{
			return;
		}
		try
		{
			lastSig = DeclSig();
		}
		catch
		{
		}
		DispatcherTimer dispatcherTimer = new DispatcherTimer();
		dispatcherTimer.Interval = TimeSpan.FromMilliseconds(700.0);
		syncTimer = dispatcherTimer;
		syncTimer.Tick += (object s, EventArgs e) =>
		{
			try
			{
				string text = DeclSig();
				if (!(text == lastSig))
				{
					bool flag = (DisposableWrapper)(object)pal != (DisposableWrapper)null && ((Autodesk.AutoCAD.Windows.Window)pal).Visible && palHost != null;
					bool flag2 = window != null && window.IsVisible && refreshAction != null && host != null && object.ReferenceEquals(host.Content, refreshView);
					if (flag)
					{
						RefreshPalette();
					}
					if (flag2)
					{
						if (Keyboard.FocusedElement is System.Windows.Controls.TextBox)
						{
							return;
						}
						RefreshIfShown();
					}
					lastSig = text;
				}
			}
			catch
			{
			}
		};
		syncTimer.Start();
	}

	private static void KeepScroll(Action a)
	{
		double num = 0.0;
		if (host.Content is Grid grid)
		{
			foreach (object child in grid.Children)
			{
				if (child is ScrollViewer scrollViewer)
				{
					num = scrollViewer.VerticalOffset;
				}
			}
		}
		a();
		if (!(host.Content is Grid grid2))
		{
			return;
		}
		foreach (object child2 in grid2.Children)
		{
			if (child2 is ScrollViewer scrollViewer2)
			{
				ScrollViewer keep = scrollViewer2;
				double o = num;
				host.Dispatcher.BeginInvoke(DispatcherPriority.Loaded, (Action)(() =>
				{
					keep.ScrollToVerticalOffset(o);
				}));
			}
		}
	}

	private static void AfterDecl()
	{
		if ((DisposableWrapper)(object)pal != (DisposableWrapper)null)
		{
			RefreshPalette();
		}
		if (refreshAction != null && host != null)
		{
			KeepScroll(refreshAction);
		}
		else if ((DisposableWrapper)(object)pal == (DisposableWrapper)null)
		{
			ShowDeclarationCatalog();
		}
	}

	private static void DeclareFromCatalog(DeclarationRow r)
	{
		if (r.Kind == "DS")
		{
			PickDimStyle(r.Key, r.Label, r.Declared ? r.Value : "");
			AfterDecl();
		}
		else if (r.Kind == "T")
		{
			string text = Ask("PC Tool", r.Label + " (để trống = tự nhận):", r.Declared ? r.Value : "");
			if (text != null)
			{
				RegSet(r.Key, text);
				AfterDecl();
			}
		}
		else if (r.Kind == "TG")
		{
			RegSet(r.Key, (r.Value == "Bật") ? "0" : "1");
			AfterDecl();
		}
		else if (EnsurePcPath())
		{
			Send(FireInit() + PickCmd(r.Kind, r.Key, r.Label) + "(kb:load)(princ))");
			SetStatus("Đã mở lệnh chọn trong AutoCAD. Chọn xong, bấm LÀM MỚI hoặc rê chuột vào bảng.");
		}
	}

	private static string StatusText(DeclarationRow r)
	{
		string text = r.Status ?? "";
		if (text.Length == 0)
		{
			return text;
		}
		string[] array = text.Split(new string[1] { " · " }, StringSplitOptions.None);
		for (int i = 0; i < array.Length; i++)
		{
			string text2 = array[i].ToLowerInvariant();
			if (text2.Length > 0)
			{
				array[i] = char.ToUpperInvariant(text2[0]) + text2.Substring(1);
			}
		}
		return string.Join(" · ", array);
	}

	private static string ShapeData(string key, out string[] p, out double th, out double[] dash, out string txt, out double tx, out double ty, out double fs, out bool round)
	{
		th = 2.0;
		dash = null;
		txt = null;
		tx = 42.0;
		ty = 9.0;
		fs = 12.0;
		round = false;
		p = null;
		string text = "M32,17 A10,10 0 1 0 52,17 A10,10 0 1 0 32,17 Z";
		switch (key)
		{
		case "Wall":
		case "XuongWall":
		case "KhoWall":
			p = new string[1] { "M4,17 H80" };
			th = 5.0;
			break;
		case "HallWall":
		case "Main":
			p = new string[1] { "M4,17 H80" };
			th = 2.5;
			break;
		case "Ridge":
		case "Apex":
			p = new string[1] { "M6,27 L42,7 L78,27" };
			th = 2.5;
			break;
		case "Beam":
			p = new string[2] { "M4,12 H80", "M4,22 H80" };
			th = 1.5;
			dash = new double[2] { 4.0, 2.0 };
			break;
		case "Door":
		case "RoomDoor":
			p = new string[3] { "M4,25 H24", "M60,25 H80", "M24,25 V8 A17,17 0 0 1 41,25" };
			break;
		case "Col":
			p = new string[3] { "M32,7 H52 V27 H32 Z", "M32,7 L52,27", "M52,7 L32,27" };
			break;
		case "ExitPath":
		case "ExWire":
			p = new string[1] { "M4,17 H80" };
			th = 2.5;
			dash = new double[2] { 3.6, 2.0 };
			break;
		case "RoomWall":
			p = new string[2] { "M4,13 H80", "M4,21 H80" };
			break;
		case "WLay":
			p = new string[1] { "M4,17 H80" };
			th = 2.5;
			dash = new double[2] { 0.4, 2.0 };
			round = true;
			break;
		case "EmWire":
			p = new string[1] { "M4,17 L13,10 L22,24 L31,10 L40,24 L49,10 L58,24 L67,10 L76,17" };
			break;
		case "BlkUp":
			p = new string[3] { "M33,17 A9,9 0 1 0 51,17 A9,9 0 1 0 33,17 Z", "M42,24 V10", "M38,14 L42,10 L46,14" };
			break;
		case "BlkDn":
			p = new string[3] { "M33,17 A9,9 0 1 0 51,17 A9,9 0 1 0 33,17 Z", "M42,10 V24", "M38,20 L42,24 L46,20" };
			break;
		case "CabS":
			p = new string[2] { "M30,6 H54 V28 H30 Z", "M37,17 A5,5 0 1 0 47,17 A5,5 0 1 0 37,17 Z" };
			break;
		case "CabD":
			p = new string[2] { "M24,6 H60 V28 H24 Z", "M42,6 V28" };
			break;
		case "ExtBlk":
			p = new string[2] { "M35,10 A5,5 0 0 1 49,10 V24 A5,5 0 0 1 35,24 Z", "M42,5 V3" };
			break;
		case "DBlk":
			p = new string[1] { text };
			txt = "S";
			break;
		case "HBlk":
			p = new string[1] { text };
			txt = "H";
			break;
		case "BmBlk":
			p = new string[3] { "M12,8 V26", "M72,8 V26", "M12,17 H72" };
			break;
		case "DrBlks":
			p = new string[1] { "M30,25 H54 L50,22 V15 A8,8 0 0 0 34,15 V22 Z" };
			break;
		case "DrSup":
		case "DrOut":
			p = new string[2] { "M32,8 H52 V26 H32 Z", "M39,17 A3,3 0 1 0 45,17 A3,3 0 1 0 39,17 Z" };
			break;
		case "PbBlks":
			p = new string[2] { text, "M38,17 A4,4 0 1 0 46,17 A4,4 0 1 0 38,17 Z" };
			break;
		case "RoomLamp":
			p = new string[3] { "M30,10 H54 V24 H30 Z", "M30,10 L54,24", "M54,10 L30,24" };
			break;
		case "TechBlk":
			p = new string[2] { "M28,7 H56 V27 H28 Z", "M28,7 L56,27" };
			break;
		case "EolBlk":
			p = new string[1] { "M10,17 H26 L29,10 L35,24 L41,10 L47,24 L50,17 H66" };
			break;
		case "NoteBlk":
			p = new string[3] { "M30,7 H54 V27 H30 Z", "M35,14 H49", "M35,20 H45" };
			break;
		case "ExBlk":
			p = new string[1] { "M14,7 H70 V27 H14 Z" };
			txt = "EXIT";
			ty = 10.0;
			break;
		case "ExArr":
			p = new string[3] { "M14,7 H70 V27 H14 Z", "M52,17 H64", "M60,13 L64,17 L60,21" };
			txt = "EXIT";
			tx = 34.0;
			ty = 10.0;
			fs = 11.0;
			break;
		case "Ex2Arr":
			p = new string[5] { "M8,7 H76 V27 H8 Z", "M12,17 H24", "M16,13 L12,17 L16,21", "M60,17 H72", "M68,13 L72,17 L68,21" };
			txt = "EXIT";
			ty = 10.0;
			fs = 11.0;
			break;
		case "EmBlk":
			p = new string[3] { "M32,17 A10,10 0 1 0 52,17 A10,10 0 1 0 32,17 Z", "M36,14 L42,18 L48,14", "M42,12 V22" };
			break;
		}
		return key;
	}

	private static UIElement ShapeFor(string key, bool on)
	{
		ShapeData(key, out var p, out var th, out var dash, out var txt, out var tx, out var ty, out var fs, out var round);
		if (p == null)
		{
			return T("—", 11.0, muted, bold: false);
		}
		Canvas canvas = new Canvas();
		canvas.Width = 84.0;
		canvas.Height = 34.0;
		Canvas canvas2 = canvas;
		string[] array = p;
		foreach (string source in array)
		{
			System.Windows.Shapes.Path path = new System.Windows.Shapes.Path();
			path.Data = Geometry.Parse(source);
			path.Stroke = System.Windows.Media.Brushes.White;
			path.StrokeThickness = th;
			path.StrokeLineJoin = PenLineJoin.Round;
			System.Windows.Shapes.Path path2 = path;
			if (dash != null)
			{
				path2.StrokeDashArray = new DoubleCollection(dash);
			}
			if (round)
			{
				path2.StrokeDashCap = PenLineCap.Round;
			}
			canvas2.Children.Add(path2);
		}
		if (txt != null)
		{
			TextBlock textBlock = new TextBlock();
			textBlock.Text = txt;
			textBlock.Width = 84.0;
			textBlock.TextAlignment = TextAlignment.Center;
			textBlock.FontSize = fs;
			textBlock.FontWeight = FontWeights.Bold;
			textBlock.Foreground = System.Windows.Media.Brushes.White;
			TextBlock element = textBlock;
			Canvas.SetLeft(element, tx - 42.0);
			Canvas.SetTop(element, ty);
			canvas2.Children.Add(element);
		}
		Viewbox viewbox = new Viewbox();
		viewbox.Width = 64.0;
		viewbox.Height = 26.0;
		viewbox.Child = canvas2;
		viewbox.Opacity = (on ? 1.0 : 0.3);
		viewbox.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		viewbox.VerticalAlignment = VerticalAlignment.Center;
		viewbox.Margin = new Thickness(2.0, 0.0, 2.0, 0.0);
		return viewbox;
	}

	private static Grid DeclarationGrid()
	{
		Grid grid = new Grid();
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(1.5, GridUnitType.Star)
		});
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(1.3, GridUnitType.Star)
		});
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(2.2, GridUnitType.Star)
		});
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(58.0)
		});
		return grid;
	}

	private static UIElement DeclarationHeader()
	{
		Grid grid = DeclarationGrid();
		grid.Margin = new Thickness(8.0, 2.0, 8.0, 2.0);
		string[] array = new string[3] { "Tên khai báo", "Tình trạng", "Tên layer/block" };
		for (int i = 0; i < array.Length; i++)
		{
			TextBlock element = T(array[i], 10.0, muted, bold: true);
			Grid.SetColumn(element, i);
			grid.Children.Add(element);
		}
		return grid;
	}

	private static UIElement DeclarationEntry(DeclarationRow r)
	{
		Grid grid = DeclarationGrid();
		bool flag = r.Group == "Thuộc tính";
		_ = r.Declared;
		string x;
		if (flag)
		{
			x = "Tùy chọn";
		}
		else if (r.Required)
		{
			x = "Bắt buộc";
		}
		else
		{
			x = ((r.Key == "BlkUp" || r.Key == "BlkDn") ? "Ít nhất 1 loại" : "Tùy chọn");
		}
		TextBlock textBlock = T(r.Label, 12.0, System.Windows.Media.Brushes.White, bold: false);
		textBlock.VerticalAlignment = VerticalAlignment.Center;
		StackPanel stackPanel = new StackPanel();
		stackPanel.VerticalAlignment = VerticalAlignment.Center;
		StackPanel stackPanel2 = stackPanel;
		stackPanel2.Children.Add(T(StatusText(r), 10.0, r.Valid ? teal : warn, bold: true));
		if (!r.Declared && !flag)
		{
			stackPanel2.Children.Add(T(x, 9.0, muted, bold: false));
		}
		string x2;
		if (r.Declared)
		{
			x2 = r.Value;
		}
		else
		{
			x2 = (flag ? r.Value : "—");
		}
		TextBlock textBlock2 = T(x2, 11.0, (r.Declared || flag) ? System.Windows.Media.Brushes.White : muted, bold: false);
		textBlock2.VerticalAlignment = VerticalAlignment.Center;
		StackPanel stackPanel3 = new StackPanel();
		stackPanel3.VerticalAlignment = VerticalAlignment.Center;
		StackPanel stackPanel4 = stackPanel3;
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		System.Windows.Controls.Button button2 = button;
		string content;
		if (r.Kind == "TG")
		{
			content = ((r.Value == "Bật") ? "TẮT" : "BẬT");
		}
		else if (r.Kind == "T")
		{
			content = "SỬA";
		}
		else
		{
			content = (r.Declared ? "ĐỔI" : "CHỌN");
		}
		button2.Content = content;
		button.FontSize = 11.0;
		button.FontWeight = FontWeights.SemiBold;
		button.Padding = new Thickness(9.0, 3.0, 9.0, 3.0);
		button.Background = panel;
		button.Foreground = teal;
		button.BorderBrush = lineBr;
		button.BorderThickness = new Thickness(1.0);
		button.Cursor = System.Windows.Input.Cursors.Hand;
		System.Windows.Controls.Button button3 = button;
		button3.Click += (object s, RoutedEventArgs e) =>
		{
			DeclareFromCatalog(r);
		};
		stackPanel4.Children.Add(button3);
		if (r.Declared && r.Kind != "TG")
		{
			System.Windows.Controls.Button button4 = new System.Windows.Controls.Button();
			button4.Content = "XÓA";
			button4.FontSize = 9.0;
			button4.Padding = new Thickness(3.0, 2.0, 3.0, 2.0);
			button4.Margin = new Thickness(0.0, 3.0, 0.0, 0.0);
			button4.Background = panel;
			button4.Foreground = warn;
			button4.BorderBrush = lineBr;
			button4.BorderThickness = new Thickness(1.0);
			button4.Cursor = System.Windows.Input.Cursors.Hand;
			System.Windows.Controls.Button button5 = button4;
			button5.Click += (object s, RoutedEventArgs e) =>
			{
				RegSet(r.Key, "");
				SyncLisp(r.Kind);
				AfterDecl();
			};
			stackPanel4.Children.Add(button5);
		}
		Grid.SetColumn(stackPanel2, 1);
		Grid.SetColumn(textBlock2, 2);
		Grid.SetColumn(stackPanel4, 3);
		grid.Children.Add(textBlock);
		grid.Children.Add(stackPanel2);
		grid.Children.Add(textBlock2);
		grid.Children.Add(stackPanel4);
		Border border = new Border();
		border.Background = bg;
		border.BorderBrush = lineBr;
		border.BorderThickness = new Thickness(1.0);
		border.CornerRadius = new CornerRadius(3.0);
		border.Padding = new Thickness(8.0, 5.0, 8.0, 5.0);
		border.Margin = new Thickness(0.0, 0.0, 0.0, 5.0);
		border.Child = grid;
		return border;
	}

	private static void AddDeclarationSection(StackPanel p, string title, IEnumerable<DeclarationRow> rows)
	{
		List<DeclarationRow> list = rows.ToList();
		StackPanel stackPanel = new StackPanel();
		TextBlock textBlock = T(title, 13.0, teal, bold: true);
		textBlock.HorizontalAlignment = System.Windows.HorizontalAlignment.Center;
		stackPanel.Children.Add(textBlock);
		stackPanel.Children.Add(new Border
		{
			Height = 2.0,
			Background = red,
			Margin = new Thickness(0.0, 2.0, 0.0, 6.0)
		});
		stackPanel.Children.Add(DeclarationHeader());
		if (list.Count == 0)
		{
			stackPanel.Children.Add(T("Không có mục nào.", 11.0, muted, bold: false));
		}
		else
		{
			foreach (DeclarationRow item in list)
			{
				stackPanel.Children.Add(DeclarationEntry(item));
			}
		}
		p.Children.Add(new Border
		{
			Background = panel,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0),
			CornerRadius = new CornerRadius(4.0),
			Padding = new Thickness(12.0, 8.0, 12.0, 10.0),
			Margin = new Thickness(0.0, 0.0, 0.0, 9.0),
			Child = stackPanel
		});
	}

	private static void ShowDeclarationCatalog()
	{
		try
		{
			List<DeclarationRow> source = ReadDeclarationRows();
			StackPanel stackPanel = new StackPanel();
			AddDeclarationSection(stackPanel, "DANH MỤC LAYER", source.Where((DeclarationRow r) => r.Group == "Layer"));
			AddDeclarationSection(stackPanel, "DANH MỤC BLOCK", source.Where((DeclarationRow r) => r.Group == "Block"));
			AddDeclarationSection(stackPanel, "THUỘC TÍNH / KIỂU DIM", source.Where((DeclarationRow r) => r.Group == "Thuộc tính"));
			System.Windows.Controls.Button button = Action("LÀM MỚI DANH MỤC");
			button.Click += (object s, RoutedEventArgs e) =>
			{
				ShowDeclarationCatalog();
			};
			stackPanel.Children.Add(button);
			host.Content = Page("BẢNG KHAI BÁO · LAYER VÀ BLOCK", stackPanel);
			RegisterRefresh(ShowDeclarationCatalog);
		}
		catch (Exception ex)
		{
			System.Windows.MessageBox.Show(ex.Message, "PC Tool");
		}
	}

	private static void ShowDeclarationReport()
	{
		try
		{
			List<DeclarationRow> list = (from r in ReadDeclarationRows()
				where (!r.Declared || !r.Valid) && r.Group != "Thuộc tính"
				select r).ToList();
			StackPanel stackPanel = new StackPanel();
			stackPanel.Children.Add(T("Danh sách này gồm block/layer chưa khai báo hoặc đã khai báo nhưng không thấy trong bản vẽ đang mở. Mục bắt buộc được đánh dấu rõ; tùy chọn có thể khai báo khi cần.", 10.0, muted, bold: false));
			if (list.Count == 0)
			{
				stackPanel.Children.Add(Card(T("ĐÃ ĐỦ KHAI BÁO · Mọi mục đều có trong bản vẽ.", 13.0, teal, bold: true)));
			}
			else
			{
				AddDeclarationSection(stackPanel, "LAYER CHƯA KHAI BÁO", list.Where((DeclarationRow r) => r.Group == "Layer"));
				AddDeclarationSection(stackPanel, "BLOCK CHƯA KHAI BÁO", list.Where((DeclarationRow r) => r.Group == "Block"));
			}
			System.Windows.Controls.Button button = Action("XEM TOÀN BỘ DANH MỤC");
			button.Click += (object s, RoutedEventArgs e) =>
			{
				ShowDeclarationCatalog();
			};
			stackPanel.Children.Add(button);
			System.Windows.Controls.Button button2 = Action("KIỂM TRA LẠI");
			button2.Click += (object s, RoutedEventArgs e) =>
			{
				ShowDeclarationReport();
			};
			stackPanel.Children.Add(button2);
			host.Content = Page("KIỂM TRA KHAI BÁO", stackPanel);
			RegisterRefresh(ShowDeclarationReport);
		}
		catch (Exception ex)
		{
			System.Windows.MessageBox.Show(ex.Message, "PC Tool");
		}
	}

	private static void ShowSetupPage(string id)
	{
		setupPageId = id;
		ResetFields();
		paramScope = null;
		tableMode = false;
		StackPanel stackPanel = new StackPanel();
		string text = "KHAI BÁO";
		System.Windows.Controls.Button button = Action("LÀM MỚI TRẠNG THÁI");
		button.Click += (object s, RoutedEventArgs e) =>
		{
			ShowSetupPage(id);
		};
		stackPanel.Children.Add(button);
		if (id == "scale")
		{
			text = "TỶ LỆ BẢN VẼ (PCTYLE)";
			DimSection dimSection = DimGroup("TỶ LỆ BẢN VẼ", startOpen: true);
			FireText(dimSection.Body, "scale", "Tỷ lệ 1 :", RegGet("DScale"));
			System.Windows.Controls.Button button2 = Action("LƯU TỶ LỆ CHUNG");
			button2.Click += (object s, RoutedEventArgs e) =>
			{
				string text2 = Fv("scale").Trim().Replace(',', '.');
				double result = 0.0;
				if (text2 != "" && (!double.TryParse(text2, NumberStyles.Number, CultureInfo.InvariantCulture, out result) || result < 0.0))
				{
					System.Windows.MessageBox.Show("Tỷ lệ phải là số không âm; để trống hoặc 0 = giữ nguyên.", "PC Tool");
				}
				else if (EnsurePcPath())
				{
					string text3 = result.ToString("0.####", CultureInfo.InvariantCulture);
					if (result > 0.0)
					{
						Send(FireInit() + "(rb:regw \"DScale\" " + Lq(text3) + ")(setq *rb:dscv* " + text3 + ")(rb:dscmsg)(princ))");
					}
					else
					{
						Send(FireInit() + "(rb:regw \"DScale\" \"\")(setq *rb:dscv* nil)(rb:dscmsg)(princ))");
					}
				}
			};
			dimSection.Body.Children.Add(button2);
			stackPanel.Children.Add(dimSection.View);
		}
		else if (id == "arch")
		{
			text = "KHAI BÁO · 1. LAYER KIẾN TRÚC";
			SetupWallGap(stackPanel);
			DimSection dimSection2 = DimGroup("1  LAYER KIẾN TRÚC", startOpen: true);
			SetupRow(dimSection2.Body, "Layer TƯỜNG BAO", "Wall", "L", "Bắt buộc. Mỗi polyline kín = 1 khu vực.");
			SetupRow(dimSection2.Body, "Layer TƯỜNG HÀNH LANG", "HallWall", "L", "Tùy chọn. Tính như tường bao.");
			if (!pubMode)
			{
				SetupRow(dimSection2.Body, "Layer TƯỜNG KHU VỰC XƯỞNG", "XuongWall", "L", "Nhận diện tự động (PCCC): mỗi polyline khép kín = 1 khu xưởng, rải tối đa 4 m.");
				SetupRow(dimSection2.Body, "Layer TƯỜNG KHU VỰC KHO", "KhoWall", "L", "Nhận diện tự động (PCCC): mỗi polyline khép kín = 1 khu kho, rải tối đa 3 m.");
			}
			SetupRow(dimSection2.Body, "Layer NHỌN", "Ridge", "L", null);
			SetupRow(dimSection2.Body, "Layer DẦM", "Beam", "L", null);
			SetupRow(dimSection2.Body, "Layer ĐỈNH MÁI", "Apex", "L", null);
			SetupRow(dimSection2.Body, "Layer CỬA THOÁT NẠN", "Door", "L", "Bắt buộc cho chuông/đèn/nút ấn, đèn exit.");
			SetupRow(dimSection2.Body, "Layer TRỤ", "Col", "L", null);
			SetupRow(dimSection2.Body, "Layer ĐƯỜNG THOÁT NẠN", "ExitPath", "L", "Tùy chọn, dùng cho đèn exit mũi tên (cần thêm block mũi tên).");
			SetupRow(dimSection2.Body, "Layer CỬA PHÒNG", "RoomDoor", "L", "Nhà công cộng / đèn báo phòng.");
			SetupRow(dimSection2.Body, "Layer TƯỜNG PHÒNG", "RoomWall", "L", "Nhà công cộng / đèn báo phòng; nhà xưởng / kho: gian phòng có trần trên mặt cắt.");
			stackPanel.Children.Add(dimSection2.View);
		}
		else if (id == "sprinkler")
		{
			text = "KHAI BÁO · 2. HỆ CHỮA CHÁY";
			DimSection dimSection3 = DimGroup("1  LAYER", startOpen: true);
			SetupRow(dimSection3.Body, "Layer ỐNG CHÍNH (nhiều loại ống)", "Main", "LM", "Chọn nhiều đối tượng, Enter để xong. Tất cả layer đều được nối tới.");
			stackPanel.Children.Add(dimSection3.View);
			DimSection dimSection4 = DimGroup("2  BLOCK", startOpen: true);
			SetupRow(dimSection4.Body, "Block ĐẦU PHUN HƯỚNG LÊN", "BlkUp", "B", "Cần ít nhất 1 loại (lên / xuống).");
			SetupRow(dimSection4.Body, "Block ĐẦU PHUN HƯỚNG XUỐNG", "BlkDn", "B", null);
			SetupRow(dimSection4.Body, "Block TỦ VÁCH TƯỜNG ĐƠN", "CabS", "B", "Dùng cho đèn sự cố PCEX.");
			SetupRow(dimSection4.Body, "Block TỦ VÁCH TƯỜNG ĐÔI", "CabD", "B", "Phải khác block tủ đơn.");
			SetupRow(dimSection4.Body, "Block BÌNH CHỮA CHÁY", "ExtBlk", "B", null);
			StackPanel stackPanel2 = new StackPanel();
			stackPanel2.Orientation = System.Windows.Controls.Orientation.Horizontal;
			StackPanel stackPanel3 = stackPanel2;
			System.Windows.Controls.RadioButton radioButton = new System.Windows.Controls.RadioButton();
			radioButton.Content = "Hướng lên";
			radioButton.Foreground = System.Windows.Media.Brushes.White;
			radioButton.IsChecked = RegGet("SpkType") != "DN";
			radioButton.GroupName = "spkreg";
			radioButton.Margin = new Thickness(2.0, 0.0, 14.0, 0.0);
			System.Windows.Controls.RadioButton radioButton2 = radioButton;
			System.Windows.Controls.RadioButton radioButton3 = new System.Windows.Controls.RadioButton();
			radioButton3.Content = "Hướng xuống";
			radioButton3.Foreground = System.Windows.Media.Brushes.White;
			radioButton3.IsChecked = RegGet("SpkType") == "DN";
			radioButton3.GroupName = "spkreg";
			System.Windows.Controls.RadioButton radioButton4 = radioButton3;
			radioButton2.Checked += (object s, RoutedEventArgs e) =>
			{
				RegSet("SpkType", "UP");
			};
			radioButton4.Checked += (object s, RoutedEventArgs e) =>
			{
				RegSet("SpkType", "DN");
			};
			stackPanel3.Children.Add(radioButton2);
			stackPanel3.Children.Add(radioButton4);
			StackPanel stackPanel4 = new StackPanel();
			stackPanel4.Children.Add(T("Loại đầu phun đang chọn (SpkType)", 12.0, System.Windows.Media.Brushes.White, bold: true));
			stackPanel4.Children.Add(stackPanel3);
			dimSection4.Body.Children.Add(Card(stackPanel4));
			stackPanel.Children.Add(dimSection4.View);
			if (!pubMode)
			{
				DimSection roofSection = DimGroup("3  KHOẢNG CÁCH ỐNG CHÍNH ĐẾN ĐỈNH MÁI", startOpen: true);
				SetupDistance(roofSection.Body, "K/c tâm ỐNG CHÍNH → đỉnh mái (phương đứng)", "MainRoofD", "MainRoofDU", "Để trống nếu chưa khai báo; giá trị phải không âm.");
				stackPanel.Children.Add(roofSection.View);
				DimSection isoSection = DimGroup("4  ĐẦU PHUN ISO · NHÀ XƯỞNG / KHO", startOpen: true);
				SetupRow(isoSection.Body, "Block ĐẦU PHUN ISO (A)", "IsoBlkA", "B", "Block dynamic; state hướng lên / xuống tự nhận diện.");
				isoSection.Body.Children.Add(NavRow("Chọn state nguồn HƯỚNG LÊN", "Chỉ cần khi BlkUp và BlkDn dùng chung một block dynamic.", () =>
				{
					if (EnsurePcPath()) Send(FireInit() + "(kb:isopickvis \"IsoSrcUp\" \"BlkUp|BlkDn\" \"NGUON HUONG LEN\")(kb:load)(princ))");
				}));
				isoSection.Body.Children.Add(NavRow("Chọn state nguồn HƯỚNG XUỐNG", "Chỉ cần khi BlkUp và BlkDn dùng chung một block dynamic.", () =>
				{
					if (EnsurePcPath()) Send(FireInit() + "(kb:isopickvis \"IsoSrcDn\" \"BlkUp|BlkDn\" \"NGUON HUONG XUONG\")(kb:load)(princ))");
				}));
				isoSection.Body.Children.Add(NavRow("THÔNG SỐ VẼ SƠ ĐỒ NGUYÊN LÝ", "Chọn 2D / 3D, đơn vị, cao độ ống và độ dốc cho SPISO.", () =>
				{
					ShowIsoSettingsOnly();
				}));
				stackPanel.Children.Add(isoSection.View);
			}
		}
		else if (id == "fire")
		{
			text = "KHAI BÁO · 3. HỆ BÁO CHÁY";
			DimSection dimSection5 = DimGroup("1  LAYER", startOpen: true);
			SetupRow(dimSection5.Body, "Layer DÂY BÁO (để vẽ)", "WLay", "L", "Trống = mặc định DTP_ DAY 2X1.00 MM2.");
			stackPanel.Children.Add(dimSection5.View);
			DimSection dimSection6 = DimGroup("2  BLOCK", startOpen: true);
			SetupRow(dimSection6.Body, "Block ĐẦU BÁO KHÓI", "DBlk", "B", null);
			SetupRow(dimSection6.Body, "Block ĐẦU BÁO NHIỆT", "HBlk", "B", null);
			SetupRow(dimSection6.Body, "Block ĐẦU BEAM (dynamic)", "BmBlk", "B", null);
			SetupText(dimSection6.Body, "Tên thông số k/c của block BEAM", "BmProp", "Để trống = tự nhận diện trong block beam dynamic.");
			SetupRow(dimSection6.Body, "Cụm CHUÔNG / ĐÈN / NÚT ẤN (theo thứ tự)", "DrBlks", "BL", null);
			SetupRow(dimSection6.Body, "Block BỔ SUNG dọc tường", "DrSup", "BL", null);
			SetupRow(dimSection6.Body, "Block NGOÀI cửa", "DrOut", "BL", null);
			SetupRow(dimSection6.Body, "Block NÚT ẤN (nối dây báo)", "PbBlks", "BL", null);
			SetupRow(dimSection6.Body, "Block ĐÈN BÁO PHÒNG", "RoomLamp", "B", null);
			stackPanel.Children.Add(dimSection6.View);
			DimSection dimSection7 = DimGroup("3  HỘP KỸ THUẬT / ĐIỆN TRỞ CUỐI KÊNH / GHI CHÚ", startOpen: true);
			SetupRow(dimSection7.Body, "Block HỘP KỸ THUẬT", "TechBlk", "B", null);
			SetupRow(dimSection7.Body, "Block ĐIỆN TRỞ CUỐI KÊNH", "EolBlk", "B", null);
			SetupRow(dimSection7.Body, "Block GHI CHÚ (att m² + vùng)", "NoteBlk", "B", null);
			SetupText(dimSection7.Body, "Tên att DIỆN TÍCH m² trong block ghi chú", "NoteM2", "Để trống = tự nhận.");
			SetupText(dimSection7.Body, "Tên att VÙNG BÁO CHÁY trong block ghi chú", "NoteZn", "Để trống = tự nhận.");
			SetupToggle(dimSection7.Body, "Ghi kèm \"m²\" sau giá trị diện tích", "NoteUnit", "Áp dụng cho block ghi chú.");
			stackPanel.Children.Add(dimSection7.View);
		}
		else if (id == "exit")
		{
			text = "KHAI BÁO · 4. ĐÈN EXIT / SỰ CỐ";
			DimSection dimSection8 = DimGroup("4  HỆ THỐNG ĐÈN EXIT, SỰ CỐ", startOpen: true);
			SetupRow(dimSection8.Body, "Layer DÂY EXIT", "ExWire", "L", "Tùy chọn: chưa khai báo thì PCEX hỏi / tự tạo khi vẽ dây.");
			SetupRow(dimSection8.Body, "Layer DÂY SỰ CỐ", "EmWire", "L", null);
			SetupRow(dimSection8.Body, "Block ĐÈN EXIT LỐI THOÁT", "ExBlk", "B", "Mỗi cửa thoát nạn 1 đèn.");
			SetupRow(dimSection8.Body, "Block ĐÈN EXIT MŨI TÊN", "ExArr", "B", "Cần khi có layer ĐƯỜNG THOÁT NẠN.");
			SetupRow(dimSection8.Body, "Block ĐÈN EXIT 2 MŨI TÊN", "Ex2Arr", "B", "Cần khi có layer ĐƯỜNG THOÁT NẠN.");
			SetupRow(dimSection8.Body, "Block ĐÈN SỰ CỐ", "EmBlk", "B", null);
			stackPanel.Children.Add(dimSection8.View);
			StackPanel stackPanel5 = FixedDimGroup("LAYER LIÊN QUAN (khai báo ở mục 1)");
			stackPanel.Children.Add(Card(stackPanel5));
		}
		else
		{
			text = "KHAI BÁO · 5. KIỂU DIM";
			DimSection dimSection9 = DimGroup("5  KIỂU DIM (dùng cho PCDIM)", startOpen: true);
			SetupRow(dimSection9.Body, "Kiểu DIM đầu phun / đầu báo / beam / exit", "DimAuto", "DS", null);
			SetupRow(dimSection9.Body, "Kiểu DIM nút ấn (riêng)", "DimBtn", "DS", null);
			stackPanel.Children.Add(dimSection9.View);
		}
		host.Content = Page(text, stackPanel);
		RegisterRefresh(() =>
		{
			ShowSetupPage(id);
		});
	}

	private static void SetArea(string t)
	{
		areaText = t;
		if (areaNote != null)
		{
			areaNote.Inlines.Clear();
			areaNote.Inlines.Add(new System.Windows.Documents.Run("Vùng đang nhớ: "));
			areaNote.Inlines.Add(new System.Windows.Documents.Run(areaText)
			{
				Foreground = teal,
				FontWeight = FontWeights.Bold
			});
			areaNote.Inlines.Add(new System.Windows.Documents.Run(" · dùng chung cho mọi nút thiết kế bên dưới"));
		}
	}

	private static void ApplyScale(string raw)
	{
		string text = (raw ?? "").Trim().Replace(',', '.');
		if (text == RegGet("DScale"))
		{
			return;
		}
		double result = 0.0;
		if (text != "" && (!double.TryParse(text, NumberStyles.Number, CultureInfo.InvariantCulture, out result) || result < 0.0))
		{
			System.Windows.MessageBox.Show("Tỷ lệ phải là số không âm; để trống hoặc 0 = giữ nguyên.", "PC Tool");
		}
		else if (EnsurePcPath())
		{
			string text2 = result.ToString("0.####", CultureInfo.InvariantCulture);
			if (result > 0.0)
			{
				Send(FireInit() + "(rb:regw \"DScale\" " + Lq(text2) + ")(setq *rb:dscv* " + text2 + ")(rb:dscmsg)(princ))");
			}
			else
			{
				Send(FireInit() + "(rb:regw \"DScale\" \"\")(setq *rb:dscv* nil)(rb:dscmsg)(princ))");
			}
		}
	}

	private static System.Windows.Controls.Button FlatBtn(string t, System.Windows.Media.Brush fg)
	{
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = t;
		button.Background = panel;
		button.Foreground = fg;
		button.BorderBrush = lineBr;
		button.BorderThickness = new Thickness(1.0);
		button.FontWeight = FontWeights.SemiBold;
		button.FontSize = 11.0;
		button.Padding = new Thickness(11.0, 5.0, 11.0, 5.0);
		button.Margin = new Thickness(0.0, 0.0, 6.0, 6.0);
		button.Cursor = System.Windows.Input.Cursors.Hand;
		return button;
	}

	private static void AreaGroup(StackPanel p)
	{
		DimSection dimSection = DimGroup("CHỌN KHU VỰC");
		WrapPanel wrapPanel = new WrapPanel();
		Action<string, string> pick = (string msg, string area) =>
		{
			if (EnsurePcPath())
			{
				Send("(progn " + LoadPcModules() + "(setq *rb:win* (rb:pickwin) *bm:win* *rb:win*))");
				status.Text = msg;
				SetArea(area);
			}
		};
		System.Windows.Controls.Button button = FlatBtn("QUÉT CHỌN VÙNG", teal);
		button.Click += (object s, RoutedEventArgs e) =>
		{
			pick("Chọn hai góc vùng trong AutoCAD.", "Vùng quét chọn");
		};
		System.Windows.Controls.Button button2 = FlatBtn("CHỌN POLYLINE KHU VỰC", teal);
		button2.Click += (object s, RoutedEventArgs e) =>
		{
			pick("Gõ P rồi chọn polyline chứa vùng vẽ trong AutoCAD.", "Polyline khu vực");
		};
		System.Windows.Controls.Button button3 = FlatBtn("TOÀN BẢN VẼ", muted);
		button3.Click += (object s, RoutedEventArgs e) =>
		{
			if (EnsurePcPath())
			{
				Send("(progn " + LoadPcModules() + "(setq *rb:win* nil *bm:win* nil *pc:bnd* nil))");
				status.Text = "Đã bỏ vùng chọn: chạy trên toàn bản vẽ.";
				SetArea("Toàn bản vẽ");
			}
		};
		wrapPanel.Children.Add(button);
		wrapPanel.Children.Add(button2);
		wrapPanel.Children.Add(button3);
		dimSection.Body.Children.Add(wrapPanel);
		TextBlock textBlock = new TextBlock();
		textBlock.FontSize = 10.0;
		textBlock.Foreground = muted;
		textBlock.TextWrapping = TextWrapping.Wrap;
		textBlock.Margin = new Thickness(2.0, 2.0, 2.0, 2.0);
		areaNote = textBlock;
		SetArea(areaText);
		dimSection.Body.Children.Add(areaNote);
		p.Children.Add(dimSection.View);
	}

	private static void SysPage(string title, bool building, Action hub, Action<StackPanel> design, Action back = null, bool autoSel = true)
	{
		StackPanel stackPanel = new StackPanel();
		if (building)
		{
			BuildingBar(stackPanel, () =>
			{
				SysPage(title, building, hub, design, back, autoSel);
			}, autoSel);
		}
		DimSection dimSection2 = MakeGroup("THIẾT KẾ", teal);
		StackPanel stackPanel3 = new StackPanel();
		design(stackPanel3);
		dimSection2.Body.Children.Add(stackPanel3);
		stackPanel.Children.Add(dimSection2.View);
		host.Content = ((back == null) ? Page(title, stackPanel) : PageB(title, stackPanel, back, null));
	}

	private static UIElement DesignBtn(string title, string sub, Action a)
	{
		return NavRowBig(title, sub, a);
	}

	private static UIElement DeleteBtn(string title, string sub, Action a)
	{
		return NavRowC(title, sub, a, red);
	}

	private static void HubPage(string title, Action back, Action<StackPanel> fill)
	{
		StackPanel stackPanel = new StackPanel();
		DimSection dimSection = DimGroup("BẢNG THIẾT LẬP");
		fill(dimSection.Body);
		stackPanel.Children.Add(dimSection.View);
		host.Content = PageB(title, stackPanel, back, null);
	}

	private static void DimRunSaved()
	{
		DimRun();
	}

	private static void ShowDim()
	{
		StackPanel stackPanel = new StackPanel();
		DimSection dimSection = DimGroup("CHỌN HỆ THỐNG CẦN DIM");
		SolidColorBrush accent = new SolidColorBrush(System.Windows.Media.Color.FromRgb(75, 123, byte.MaxValue));
		dimSection.Body.Children.Add(NavRowC("1  Dim hệ thống chữa cháy", "Giữa các đầu phun · từ đầu phun đến tường · nhánh đến dầm", () =>
		{
			ShowDimGroup("A");
		}, accent));
		dimSection.Body.Children.Add(NavRowC("2  Dim hệ thống báo cháy", "Đầu báo khói / nhiệt / beam · đỉnh mái · dầm · nút ấn", () =>
		{
			ShowDimGroup("B");
		}, accent));
		dimSection.Body.Children.Add(NavRowC("3  Dim hệ thống đèn exit, sự cố", "Đèn exit · đèn sự cố", () =>
		{
			ShowDimGroup("C");
		}, accent));
		stackPanel.Children.Add(dimSection.View);
		DimSection dimSection2 = DimGroup("BẢNG THÔNG SỐ ĐẦY ĐỦ");
		dimSection2.Body.Children.Add(NavRow("Bảng thông số DIM · Tool Palette", "Cả 3 hệ thống trong một bảng", () =>
		{
			ShowSectionTable("DIM");
		}));
		stackPanel.Children.Add(dimSection2.View);
		host.Content = Page("D  DIM KHOẢNG CÁCH · PCDIM", stackPanel);
	}

	private static void ShowDimGroup(string g)
	{
		string title;
		string text;
		string[][] items;
		if (g == "A")
		{
			title = "1  DIM HỆ THỐNG CHỮA CHÁY";
			text = "hệ thống chữa cháy";
			items = new string[3][]
			{
				new string[2] { "spk", "Khoảng cách giữa các đầu phun" },
				new string[2] { "spkw", "Từ đầu phun đến tường" },
				new string[2] { "spkbm", "Nhánh đầu phun đến dầm" }
			};
		}
		else if (g == "B")
		{
			title = "2  DIM HỆ THỐNG BÁO CHÁY";
			text = "hệ thống báo cháy";
			items = new string[6][]
			{
				new string[2] { "smoke", "Đầu báo khói" },
				new string[2] { "heat", "Đầu báo nhiệt" },
				new string[2] { "beam", "Đầu báo tia chiếu (beam)" },
				new string[2] { "apx", "Đầu báo đến đỉnh mái" },
				new string[2] { "smbm", "Đầu báo khói đến dầm" },
				new string[2] { "btn", "Chuông · đèn · nút ấn báo cháy" }
			};
		}
		else
		{
			title = "3  DIM HỆ THỐNG ĐÈN EXIT, SỰ CỐ";
			text = "đèn exit, sự cố";
			items = new string[2][]
			{
				new string[2] { "exit", "Đèn exit" },
				new string[2] { "emg", "Đèn sự cố" }
			};
		}
		string[] pool = items.Select((string[] x) => x[0]).ToArray();
		StackPanel stackPanel = new StackPanel();
		StackPanel stackPanel2 = new StackPanel();
		TableGroup(stackPanel2, "NHÓM DIM CẦN CHẠY", (StackPanel t) =>
		{
			string[][] array = items;
			foreach (string[] array2 in array)
			{
				DimChk(t, array2[0], array2[1]);
			}
		});
		TableGroup(stackPanel2, "THIẾT LẬP CHUNG", (StackPanel t) =>
		{
			DimTxt(t, "Tỷ lệ bản vẽ 1 :", "UI_dim_scale", DimScaleText());
			DimCombo(t, "Đơn vị", "UI_dim_unit", new string[3] { "mm", "cm", "m" }, "mm");
			DimTxt(t, "Cách tường (mm)", "UI_dim_off", "600");
			DimCombo(t, "Vị trí dim so với tường", "UI_dim_pos", new string[3] { "Mặc định", "Ngoài tường", "Trong tường" }, "Mặc định");
			if (g == "A")
			{
				System.Windows.Controls.CheckBox checkBox = new System.Windows.Controls.CheckBox
				{
					IsChecked = (RegOr("UI_dim_all", "1") == "1"),
					HorizontalAlignment = System.Windows.HorizontalAlignment.Left
				};
				checkBox.Checked += (object x, RoutedEventArgs y) =>
				{
					RegSet("UI_dim_all", "1");
				};
				checkBox.Unchecked += (object x, RoutedEventArgs y) =>
				{
					RegSet("UI_dim_all", "0");
				};
				t.Children.Add(TableRow("Dim mọi hàng/cột đầu phun", checkBox));
			}
		});
		stackPanel.Children.Add(new Border
		{
			Background = panel,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0),
			CornerRadius = new CornerRadius(4.0),
			Padding = new Thickness(12.0, 8.0, 12.0, 10.0),
			Margin = new Thickness(0.0, 0.0, 0.0, 9.0),
			Child = stackPanel2
		});
		DimSection dimSection = MakeGroup("THIẾT KẾ", teal);
		dimSection.Body.Children.Add(DesignBtn("Chạy dim " + text, "chỉ các mục đã tích ở trên", () =>
		{
			DimRunIds(pool);
		}));
		dimSection.Body.Children.Add(DeleteBtn("Xóa dim lần vừa chạy", null, () =>
		{
			DimUndo_Click(null, null);
		}));
		stackPanel.Children.Add(dimSection.View);
		host.Content = PageB(title, stackPanel, () =>
		{
			ShowDim();
		}, null);
	}

	private static void ExtSubmit()
	{
		if (EnsurePcPath())
		{
			string text = Fv("extLevel");
			string text2;
			if (text.StartsWith("Cao"))
			{
				text2 = "H";
			}
			else
			{
				text2 = (text.StartsWith("Thấp") ? "L" : "M");
			}
			int num;
			if (text2 == "H")
			{
				num = 100;
			}
			else
			{
				num = ((text2 == "L") ? 300 : 150);
			}
			Send(FireInit() + "(if (boundp 'bn:run) (progn (setq *bn:level* \"" + text2 + "\" *bn:area* " + num + PubLisp() + ") (bn:run)) (princ \"\\nChua co ham ve binh chua chay (bn:run) trong bo LISP dang dung.\"))(princ))");
		}
	}

	private static void ExtBuild(StackPanel p)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "VẼ BÌNH CHỮA CHÁY", (StackPanel g) =>
		{
			FireChoice(g, "extLevel", "Mức nguy hiểm cháy", new string[3] { "Cao · 100 m²", "Trung bình · 150 m²", "Thấp · 300 m²" }, 1);
		});
	}

	private static void ShowExtSettings()
	{
		paramScope = "ext";
		SpecialSettingsPage("VẼ BÌNH CHỮA CHÁY", null, ExtBuild, ExtSubmit);
	}

	private static void SpkSwapBuild(StackPanel p)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "1  ĐỔI LOẠI ĐẦU PHUN", (StackPanel g) =>
		{
			FireChoice(g, "swapDir", "Đổi", new string[2] { "Hướng lên → Hướng xuống", "Hướng xuống → Hướng lên" }, 0);
		});
	}

	private static void SpkSwapSubmit()
	{
		if (EnsurePcPath())
		{
			string text = ((Fv("swapDir") ?? "").StartsWith("Hướng xuống") ? "DN" : "UP");
			Send(FireInit() + "(if (boundp 'spk:swap) (spk:swap \"" + text + "\") (princ \"\\nChua co ham spk:swap: hay bam NAP LAI (hoac chay PCLOAD).\")) (princ))");
		}
	}

	private static void ShowSpkSwapSettings()
	{
		paramScope = "spk";
		SpecialSettingsPage("ĐỔI LOẠI ĐẦU PHUN", null, SpkSwapBuild, SpkSwapSubmit, ShowSprStep, "‹  QUAY LẠI");
	}

	// ===== MẶT CẮT NHÀ XƯỞNG / KHO: vẽ nhanh (PCXSEC / PCXSECSPK) + dim nhanh =====
	private static void RunXuongCmd(string cmd)
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show(cmd + " chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho ở thanh chọn loại công trình rồi chạy lại.", "PC Tool");
			return;
		}
		RunNative(cmd);
	}

	// Ô nhập gắn trực tiếp với khóa registry (đồng bộ với bảng khai báo / hộp thoại LISP)
	private static void RegText(StackPanel p, string key, string label, string regKey, string def)
	{
		string cur = RegGet(regKey);
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = ((cur.Length > 0) ? cur : def),
			Padding = new Thickness(4.0),
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			MinWidth = 85.0
		};
		tb.TextChanged += (object s, TextChangedEventArgs e) =>
		{
			RegSet(regKey, tb.Text.Trim());
		};
		fireFields[key] = tb;
		AddField(p, label, tb);
	}

	private static void RegChoice(StackPanel p, string key, string label, string regKey, string[] options, int selected)
	{
		string cur = RegGet(regKey);
		int idx = ((cur.Length > 0) ? Array.IndexOf(options, cur) : (-1));
		System.Windows.Controls.ComboBox cb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = options,
			SelectedIndex = ((idx >= 0) ? idx : selected),
			MinWidth = 100.0
		};
		cb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
		{
			if (cb.SelectedItem != null)
			{
				RegSet(regKey, cb.SelectedItem.ToString());
			}
		};
		fireFields[key] = cb;
		AddField(p, label, cb);
	}

	private static bool SecNum(string key, string label, bool strict, out string text)
	{
		text = (Fv(key) ?? "").Trim().Replace(',', '.');
		if (!double.TryParse(text, NumberStyles.Number, CultureInfo.InvariantCulture, out var v) || (strict ? (v <= 0.0) : (v < 0.0)))
		{
			System.Windows.MessageBox.Show(label + " phải là số " + (strict ? "lớn hơn 0." : "không âm."), "PCXSEC");
			return false;
		}
		return true;
	}

	// Danh sách visibility state đọc trực tiếp từ block động MCDAUPHUN (chèn thử trong transaction rồi hủy)
	private static List<string> SectionHeadStates()
	{
		List<string> list = new List<string>();
		try
		{
			Document doc = Application.DocumentManager.MdiActiveDocument;
			if (doc == null)
			{
				return list;
			}
			using (doc.LockDocument())
			{
			// bản vẽ chưa có MCDAUPHUN -> chép định nghĩa từ thư viện (giống LISP xlib:need)
			LibEnsure(doc.Database, "MCDAUPHUN");
			using (Transaction tr = doc.Database.TransactionManager.StartTransaction())
			{
				BlockTable bt = (BlockTable)tr.GetObject(doc.Database.BlockTableId, OpenMode.ForRead);
				if (bt.Has("MCDAUPHUN"))
				{
					BlockTableRecord space = (BlockTableRecord)tr.GetObject(doc.Database.CurrentSpaceId, OpenMode.ForWrite);
					BlockReference br = new BlockReference(Point3d.Origin, bt["MCDAUPHUN"]);
					space.AppendEntity(br);
					tr.AddNewlyCreatedDBObject(br, true);
					foreach (DynamicBlockReferenceProperty prop in br.DynamicBlockReferencePropertyCollection)
					{
						if (prop.ReadOnly || list.Count > 0)
						{
							continue;
						}
						string[] values = prop.GetAllowedValues().OfType<string>().ToArray();
						if (values.Length >= 2 || prop.PropertyName.ToUpperInvariant().Contains("VISIBILITY"))
						{
							list.AddRange(values);
						}
					}
				}
				tr.Abort();
			}
			}
		}
		catch (Exception)
		{
			list.Clear();
		}
		return list;
	}

	private static void SectionStateField(StackPanel p, string key, string label, string regKey, List<string> states)
	{
		if (states.Count == 0)
		{
			RegText(p, key, label, regKey, "");
			return;
		}
		List<string> items = new List<string> { "" };
		items.AddRange(states);
		string cur = RegGet(regKey);
		int idx = items.FindIndex((string x) => string.Equals(x, cur, StringComparison.OrdinalIgnoreCase));
		RegChoice(p, key, label, regKey, items.ToArray(), (idx >= 0) ? idx : 0);
	}

	// Đơn vị nhập chiều cao mặt cắt: mỗi lần mở trang luôn là mm (giống xsp:iumm bên LISP).
	// Số đã lưu theo cm / m từ lần trước được đổi sang mm; nếu đổi ra quá lớn (> 200 m) thì số đó vốn đã là mm, giữ nguyên.
	private static void SectionHeightsToMm()
	{
		string unit = RegGet("UI_xsec_secIu");
		if (unit != "cm" && unit != "m")
		{
			return;
		}
		double factor = ((unit == "cm") ? 10.0 : 1000.0);
		foreach (string key in new string[2] { "UI_xsec_secH1", "UI_xsec_secH2" })
		{
			if (double.TryParse(RegGet(key).Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out var v) && v * factor <= 200000.0)
			{
				RegSet(key, (v * factor).ToString("0.####", CultureInfo.InvariantCulture));
			}
		}
		RegSet("UI_xsec_secIu", "mm");
	}

	// Kết quả nhận diện kiểu mái của lần vẽ PCXSECSPK gần nhất (LISP ghi XSpkRoofType / XSpkRoofSrc / XSpkRoofWhy / XSpkRoofWid)
	private static string RoofWhyText(string why)
	{
		switch (why)
		{
		case "NOLAYER":
			return "chưa khai báo layer NÓC GIÓ (mục Nhọn) hoặc layer không còn trong bản vẽ";
		case "BADDATA":
			return "layer NÓC GIÓ có đối tượng lỗi / không hỗ trợ (ARC, SPLINE...)";
		case "ONEPT":
			return "đường cắt chỉ cắt layer NÓC GIÓ tại 1 điểm (chỉ chạm 1 mép)";
		case "DEGEN":
			return "đường cắt trùng / nằm dọc theo một cạnh nóc gió";
		case "BADW":
			return "bề rộng nóc gió đo được bằng 0 hoặc quá nhỏ";
		case "AMBIG":
			return "nhiều cấu hình nóc gió chồng lấn, không phân biệt được";
		case "OFFAPEX":
			return "hai mép nóc gió không bao quanh đỉnh mái trên đường cắt";
		case "GEOM":
			return "không dựng được mặt cắt tại vị trí đã chọn";
		case "CANCEL":
			return "đã hủy chọn vị trí cắt";
		case "NOPARAM":
			return "chưa khai báo thông số nóc gió";
		default:
			return why;
		}
	}

	private static string RoofLastText()
	{
		string src = (RegGet("XSpkRoofSrc") ?? "").Trim().ToUpperInvariant();
		string type = (RegGet("XSpkRoofType") ?? "").Trim().ToUpperInvariant();
		string why = (RegGet("XSpkRoofWhy") ?? "").Trim().ToUpperInvariant();
		string wid = (RegGet("XSpkRoofWid") ?? "").Trim();
		if (src.Length == 0)
		{
			return "chưa có.";
		}
		if (src == "FAIL")
		{
			return "KHÔNG nhận diện được – " + RoofWhyText(why) + ".";
		}
		string how = ((src == "AUTO") ? "tự nhận diện" : "chọn tay");
		if (type == "VENT")
		{
			return how + " → MÁI CÓ NÓC GIÓ" + ((wid.Length > 0) ? (", bề rộng " + wid) : "") + ".";
		}
		if (type == "GABLE")
		{
			return how + " → MÁI DỐC 2 CÁNH (không nóc gió).";
		}
		return "chưa có.";
	}

	// ===== Layer để vẽ ống chính / ống nhánh / đầu phun / ty treo của mặt cắt (sàn, tường, mái giữ nguyên layer cũ) =====
	// Registry XSecLay: trống = mặc định "DTP_BLOCK 2" ; "-" = kiểu cũ (theo layer của mặt bằng).
	private const string SecLayerDefault = "DTP_BLOCK 2";
	private const string SecLayerOld = "(kiểu cũ: theo layer của mặt bằng)";

	private static List<string> SectionLayerNames()
	{
		List<string> list = new List<string>();
		try
		{
			Document doc = Application.DocumentManager.MdiActiveDocument;
			if (doc == null)
			{
				return list;
			}
			using (Transaction tr = doc.Database.TransactionManager.StartOpenCloseTransaction())
			{
				LayerTable lt = (LayerTable)tr.GetObject(doc.Database.LayerTableId, OpenMode.ForRead);
				foreach (ObjectId id in lt)
				{
					LayerTableRecord rec = (LayerTableRecord)tr.GetObject(id, OpenMode.ForRead);
					if (!rec.IsDependent)
					{
						list.Add(rec.Name);
					}
				}
			}
		}
		catch
		{
		}
		list.Sort(StringComparer.OrdinalIgnoreCase);
		return list;
	}

	private static void SectionLayerField(StackPanel g)
	{
		string cur = (RegGet("XSecLay") ?? "").Trim();
		string want = ((cur.Length == 0) ? SecLayerDefault : cur);
		List<string> items = new List<string> { SecLayerOld };
		items.AddRange(SectionLayerNames());
		int idx = 0;
		if (want != "-")
		{
			idx = items.FindIndex(1, (string x) => string.Equals(x, want, StringComparison.OrdinalIgnoreCase));
			if (idx < 0)
			{
				items.Insert(1, want);
				idx = 1;
			}
		}
		System.Windows.Controls.ComboBox cb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = items,
			SelectedIndex = idx,
			MinWidth = 220.0
		};
		cb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
		{
			if (cb.SelectedItem != null)
			{
				RegSet("XSecLay", (cb.SelectedIndex == 0) ? "-" : cb.SelectedItem.ToString());
			}
		};
		fireFields["secLay"] = cb;
		AddField(g, "Layer vẽ ống · đầu phun · ty treo (mặt cắt)", cb);
	}

	private static void ShowSectionBasicSettings()
	{
		paramScope = "xsec";
		SpecialSettingsPage("VẼ MẶT CẮT NHÀ XƯỞNG / KHO", null, SectionBasicBuild, SectionBasicSubmit, ShowSecGroup, "‹  QUAY LẠI");
	}

	// Đơn vị nóc gió luôn là mm: đổi số đã lưu theo cm / m từ trước sang mm
	private static void SectionVentToMm()
	{
		foreach (string key in new string[4] { "XSpkVentTop", "XSpkVentW", "XSpkVentH", "XSpkVentP" })
		{
			string unit = RegGet(key + "U");
			if ((unit == "cm" || unit == "m") && double.TryParse(RegGet(key).Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out var v))
			{
				RegSet(key, (v * ((unit == "cm") ? 10.0 : 1000.0)).ToString("0.####", CultureInfo.InvariantCulture));
			}
			RegSet(key + "U", "mm");
		}
	}

	// 3 cao độ đặt chung một chỗ (mm) + nút pick trên bản vẽ
	private static void SectionHeightFields(StackPanel g)
	{
		g.Children.Add(NavRow("Pick cao độ trên bản vẽ", "Pick cos sàn ±0.00 → diềm mái → đỉnh mái → nóc gió (nếu có). Đơn vị mm.", SectionPickStart));
		FireText(g, "secH1", "Chiều cao đến diềm mái (mm)", "");
		FireText(g, "secH2", "Chiều cao đến đỉnh mái (mm)", "");
		RegText(g, "secVt", "Chiều cao đến đỉnh nóc gió (mm, trống = không có)", "XSpkVentTop", "");
	}

	private static void SectionPickStart()
	{
		Document doc = Application.DocumentManager.MdiActiveDocument;
		if (doc == null || !doc.Editor.IsQuiescent)
		{
			System.Windows.MessageBox.Show("Cần mở bản vẽ và kết thúc lệnh đang chạy trước khi pick.", "PC Tool");
			return;
		}
		FocusDrawing();
		doc.SendStringToExecute("PCLPICKH\n", true, false, false);
		FocusDrawingLater();
	}

	// Pick 1 điểm và trả về chiều cao so với cos sàn (theo trục Y của UCS), phải lớn hơn min
	private static bool SectionPickHeight(AcEd.Editor ed, Point3d floor, string msg, double min, out double height)
	{
		AcEd.PromptPointOptions opt = new AcEd.PromptPointOptions(msg);
		opt.UseBasePoint = true;
		opt.BasePoint = floor;
		while (true)
		{
			AcEd.PromptPointResult res = ed.GetPoint(opt);
			height = 0.0;
			if (res.Status != AcEd.PromptStatus.OK)
			{
				return false;
			}
			height = Math.Round(res.Value.Y - floor.Y);
			if (height > min)
			{
				return true;
			}
			ed.WriteMessage("\nĐiểm này cho chiều cao " + height + " mm, phải lớn hơn " + min + " mm. Pick lại.");
		}
	}

	// Chỉ ghi kết quả khi pick đủ; bấm ESC ở bất kỳ bước nào thì giữ nguyên số cũ
	internal static void PickSectionHeights()
	{
		Document doc = Application.DocumentManager.MdiActiveDocument;
		if (doc == null)
		{
			return;
		}
		AcEd.Editor ed = doc.Editor;
		AcEd.PromptPointResult floor = ed.GetPoint("\nPick cos sàn ±0.00: ");
		if (floor.Status != AcEd.PromptStatus.OK
			|| !SectionPickHeight(ed, floor.Value, "\nPick vị trí diềm mái: ", 0.0, out var h1)
			|| !SectionPickHeight(ed, floor.Value, "\nPick vị trí đỉnh mái: ", h1, out var h2))
		{
			return;
		}
		AcEd.PromptKeywordOptions ask = new AcEd.PromptKeywordOptions("\nCó nóc gió không?");
		ask.Keywords.Add("Co", "Co", "Co");
		ask.Keywords.Add("Khong", "Khong", "Khong");
		ask.Keywords.Default = "Khong";
		ask.AllowNone = true;
		AcEd.PromptResult answer = ed.GetKeywords(ask);
		if (answer.Status != AcEd.PromptStatus.OK && answer.Status != AcEd.PromptStatus.None)
		{
			return;
		}
		bool hasVent = answer.Status == AcEd.PromptStatus.OK && answer.StringResult == "Co";
		double top = 0.0;
		if (hasVent && !SectionPickHeight(ed, floor.Value, "\nPick vị trí đỉnh nóc gió: ", h2, out top))
		{
			return;
		}
		string t1 = h1.ToString("0", CultureInfo.InvariantCulture);
		string t2 = h2.ToString("0", CultureInfo.InvariantCulture);
		string tv = hasVent ? top.ToString("0", CultureInfo.InvariantCulture) : "";
		RegSet("UI_xsec_secH1", t1);
		RegSet("UI_xsec_secH2", t2);
		RegSet("UI_xsec_secIu", "mm");
		RegSet("XSpkVentTop", tv);
		RegSet("XSpkVentTopU", "mm");
		// Bỏ chế độ ghi đè kiểu mái nếu nó trái với câu trả lời vừa chọn
		string mode = RegGet("XSpkRoofMode").ToUpperInvariant();
		if ((hasVent && mode == "GABLE") || (!hasVent && mode == "VENT"))
		{
			RegSet("XSpkRoofMode", "AUTO");
			if (fireFields.TryGetValue("secRoof", out var roof) && roof is System.Windows.Controls.ComboBox cb)
			{
				cb.SelectedIndex = 0;
			}
		}
		SectionSetBox("secH1", t1);
		SectionSetBox("secH2", t2);
		SectionSetBox("secVt", tv);
		ed.WriteMessage("\nDiềm mái " + t1 + " mm, đỉnh mái " + t2 + " mm" + (hasVent ? (", đỉnh nóc gió " + tv + " mm.") : ", không có nóc gió."));
	}

	private static void SectionSetBox(string key, string value)
	{
		if (fireFields.TryGetValue(key, out var c) && c is System.Windows.Controls.TextBox tb)
		{
			tb.Text = value;
		}
	}

	private static void SectionBasicBuild(StackPanel p)
	{
		BuildingBar(p, ShowSectionBasicSettings);
		SectionHeightsToMm();
		FireFieldGroup(p, "1  THÔNG SỐ KIẾN TRÚC", (StackPanel g) =>
		{
			SectionHeightFields(g);
			SectionLayerField(g);
			SectionBackgroundFields(g);
		});
		FireFieldGroup(p, "2  MẶT BẰNG VÀ KHAI BÁO", (StackPanel g) =>
		{
			g.Children.Add(NavRow("Quét chọn mặt bằng", "Chọn hai góc vùng mặt bằng trong AutoCAD.", () =>
			{
				if (EnsurePcPath())
				{
					Send(FireInit() + "(setq *rb:win* (rb:pickwin) *bm:win* *rb:win* *xsec:win* *rb:win*)(princ))");
				}
			}));
			g.Children.Add(NavRow("Khai báo lớp tường bao · đỉnh mái", "Mở trang khai báo dùng chung (PCKHAIBAO).", ShowSetup));
		});
	}

	private static void SectionBasicSubmit()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("PCXSEC chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho rồi mở lại.", "PC Tool");
			return;
		}
		if (!SecNum("secH1", "Chiều cao đến diềm mái", true, out var h1) || !SecNum("secH2", "Chiều cao đỉnh công trình", true, out var h2))
		{
			return;
		}
		if (double.Parse(h2, CultureInfo.InvariantCulture) <= double.Parse(h1, CultureInfo.InvariantCulture))
		{
			System.Windows.MessageBox.Show("Chiều cao đỉnh công trình phải LỚN HƠN chiều cao đến diềm mái.", "PCXSEC");
			return;
		}
		if (EnsurePcPath())
		{
			string win = "(if *rb:win* *rb:win* (list (car (getvar \"EXTMIN\")) (cadr (getvar \"EXTMIN\")) (car (getvar \"EXTMAX\")) (cadr (getvar \"EXTMAX\"))))";
			Send(FireInit() + "(xsec:defaults)(setq *rb:un* " + Lq("mm") + " *xsec:iu* " + Lq("mm") + " *xsec:h1* " + Lq(h1) + " *xsec:h2* " + Lq(h2) + " *xsec:win* " + win + ")(xsec:exec)(princ))");
		}
	}

	// 1 dòng chữ đỏ gạch chân, nhấn đúp để mở / đóng bảng thông số.
	// Các ô vẫn được tạo khi đang đóng nên lệnh vẽ luôn đọc được giá trị.
	private static void SectionFold(StackPanel p, string title, Action<StackPanel> fill)
	{
		StackPanel box = new StackPanel
		{
			Visibility = Visibility.Collapsed
		};
		fill(box);
		TextBlock link = T(title, 13.0, System.Windows.Media.Brushes.Red, bold: true);
		link.TextDecorations = System.Windows.TextDecorations.Underline;
		link.Background = System.Windows.Media.Brushes.Transparent;
		link.Cursor = System.Windows.Input.Cursors.Hand;
		link.Margin = new Thickness(2.0, 8.0, 2.0, 8.0);
		link.ToolTip = "Nhấn đúp để mở / đóng";
		link.MouseLeftButtonDown += (s, e) =>
		{
			if (e.ClickCount == 2)
			{
				box.Visibility = ((box.Visibility == Visibility.Visible) ? Visibility.Collapsed : Visibility.Visible);
				e.Handled = true;
			}
		};
		p.Children.Add(link);
		p.Children.Add(box);
	}

	// Nền kiến trúc của mặt cắt (LISP module PCNEN đọc NenOn và các khóa Nen*, đơn vị mm)
	private static void SectionBackgroundFields(StackPanel p)
	{
		SectionDimToggle(p, "NenOn", "Vẽ nền kiến trúc cho mặt cắt");
		SectionFold(p, "Thông số nền mặt cắt kiến trúc", (StackPanel box) =>
		{
			RegText(box, "secNenWallH", "Cao tường xây, kể cả giằng (mm)", "NenWallH", "2200");
			RegText(box, "secNenCapH", "Cao giằng đỉnh tường (mm)", "NenCapH", "200");
			RegText(box, "secNenWallT", "Dày tường (mm)", "NenWallT", "180");
			RegText(box, "secNenColBase", "Tiết diện cột biên ở chân (mm)", "NenColBase", "221.5");
			RegText(box, "secNenColTop", "Tiết diện cột biên phía trên / cột giữa (mm)", "NenColTop", "520");
			RegText(box, "secNenColH", "Cao độ cột mở đủ tiết diện (mm)", "NenColH", "4000");
			RegText(box, "secNenRafD", "Cao tiết diện kèo tại cột (mm)", "NenRafD", "514");
			RegText(box, "secNenRafM", "Cao tiết diện kèo giữa nhịp (mm)", "NenRafM", "335");
			RegText(box, "secNenPurlin", "Bước xà gồ mái (mm)", "NenPurlin", "1290");
			RegText(box, "secNenGirt", "Bước xà gồ vách tối đa (mm)", "NenGirt", "1500");
			RegText(box, "secNenLevel", "Cao độ phụ của chuỗi dim bên trái (mm)", "NenLevel", "3000");
			RegText(box, "secNenVentW", "Bề rộng nóc gió khi không đo được (mm)", "NenVentW", "2992");
		});
	}

	private static void SectionBuild(StackPanel p)
	{
		BuildingBar(p, ShowSectionSettings);
		SectionHeightsToMm();
		SectionVentToMm();
		FireFieldGroup(p, "1  THÔNG SỐ KIẾN TRÚC", (StackPanel g) =>
		{
			SectionHeightFields(g);
			SectionLayerField(g);
		});
		FireFieldGroup(p, "2  THÔNG SỐ KHAI BÁO", (StackPanel sec) =>
		{
			SectionFold(sec, "Thông số nóc gió", (StackPanel box) =>
			{
				FireChoice(box, "secRoof", "Kiểu mái", new string[3] { "Tự nhận diện theo vị trí mặt cắt (mặc định)", "Ghi đè: Mái dốc 2 cánh (không nóc gió)", "Ghi đè: Mái dốc có NÓC GIÓ" }, (RegGet("XSpkRoofMode").ToUpperInvariant() == "GABLE") ? 1 : ((RegGet("XSpkRoofMode").ToUpperInvariant() == "VENT") ? 2 : 0));
				box.Children.Add(T("Nếu có nóc gió mà để trống chiều cao đỉnh nóc gió, chế độ ghi đè NÓC GIÓ dùng bộ số nhập tay (mm) bên dưới.", 10.0, muted, false));
				RegText(box, "secVw", "Nóc gió nhập tay · bề rộng (mm)", "XSpkVentW", "");
				RegText(box, "secVh", "Nóc gió nhập tay · cao tường nóc (mm)", "XSpkVentH", "");
				RegText(box, "secVp", "Nóc gió nhập tay · cao mái nóc (mm)", "XSpkVentP", "");
			});
			SectionFold(sec, "Thông số vẽ mặt cắt sprinkler", (StackPanel g) =>
			{
				g.Children.Add(NavRow("Khai báo lớp tường bao · đỉnh mái · ống chính", "Mở trang khai báo dùng chung (PCKHAIBAO).", ShowSetup));
				RegText(g, "secMrd", "K/c tâm ỐNG CHÍNH → đỉnh mái (phương đứng)", "MainRoofD", "");
				RegChoice(g, "secMrdU", "Đơn vị", "MainRoofDU", new string[3] { "mm", "cm", "m" }, 0);
				RegText(g, "secHang", "K/c ĐẦU PHUN → TY TREO (dọc trục ống nhánh)", "XSpkHangD", "200");
				RegChoice(g, "secHangU", "Đơn vị", "XSpkHangDU", new string[3] { "mm", "cm", "m" }, 0);
				RegText(g, "secSd", "K/c tâm ĐẦU PHUN → mái (vuông góc mái)", "XSpkDist", "300");
				RegChoice(g, "secSdU", "Đơn vị", "XSpkDistU", new string[3] { "mm", "cm", "m" }, 0);
				RegText(g, "secBh", "Chiều cao ống nhánh DN25 nối tê → đầu phun", "XSpkBrH", "25");
				RegChoice(g, "secBhU", "Đơn vị", "XSpkBrHU", new string[3] { "mm", "cm", "m" }, 0);
				List<string> states = SectionHeadStates();
				SectionStateField(g, "secVup", "Visibility đầu phun HƯỚNG LÊN (MCDAUPHUN)", "XSpkVisUp", states);
				SectionStateField(g, "secVdn", "Visibility đầu phun HƯỚNG XUỐNG (MCDAUPHUN)", "XSpkVisDn", states);
				RegText(g, "secRef", "Góc trục chuẩn của block (độ, trống = tự đo)", "XSpkRefAng", "");
				RegText(g, "secSc", "Hệ số hiển thị block đầu phun (1 = thật)", "XSpkScale", "1");
			});
			SectionBackgroundFields(sec);
			if (!tableMode)
			{
				SectionFold(sec, "Thông số dim", (StackPanel g) =>
				{
					SectionDimToggle(g, "XSdCh", "Chuỗi ngang: tường - các điểm - tường (mái và từng gian phòng dim riêng)");
					SectionDimToggle(g, "XSdH", "Chiều cao: đầu phun mái CAO NHẤT → sàn; trong phòng: sàn → trần");
					SectionDimToggle(g, "XSdR", "Khoảng cách: đầu phun → mái (2 đầu 2 bên mái); trong phòng: trần → đầu phun");
				});
			}
		});
	}

	private static void SectionSubmit()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("Mặt cắt chỉ dùng cho nhà xưởng / kho. Hãy chọn Nhà xưởng hoặc Nhà kho ở thanh Loại hình công trình rồi chạy lại.", "PC Tool");
			return;
		}
		if (!SecNum("secH1", "Chiều cao đến diềm mái", true, out var h1) || !SecNum("secH2", "Chiều cao đỉnh công trình", true, out var h2))
		{
			return;
		}
		if (double.Parse(h2, CultureInfo.InvariantCulture) <= double.Parse(h1, CultureInfo.InvariantCulture))
		{
			System.Windows.MessageBox.Show("Chiều cao đỉnh công trình phải LỚN HƠN chiều cao đến diềm mái.", "PCXSEC");
			return;
		}
		if (!SecNum("secMrd", "Khoảng cách tâm ống chính đến đỉnh mái", true, out var mrd) || !SecNum("secHang", "Khoảng cách đầu phun đến ty treo", true, out var hang))
		{
			return;
		}
		if (!SecNum("secSd", "Khoảng cách đầu phun đến mái", true, out var sd) || !SecNum("secBh", "Chiều cao ống nhánh DN25", true, out var bh) || !SecNum("secSc", "Hệ số hiển thị block đầu phun", true, out var sc))
		{
			return;
		}
		string vup = (Fv("secVup") ?? "").Trim();
		string vdn = (Fv("secVdn") ?? "").Trim();
		if (vup.Length == 0 && vdn.Length == 0)
		{
			System.Windows.MessageBox.Show("Chưa khai báo visibility state của MCDAUPHUN (hướng lên / hướng xuống).", "PCXSEC");
			return;
		}
		if (vup.Length > 0 && string.Equals(vup, vdn, StringComparison.OrdinalIgnoreCase))
		{
			System.Windows.MessageBox.Show("Hướng lên và hướng xuống không được chọn cùng một visibility state.", "PCXSEC");
			return;
		}
		string refAng = (Fv("secRef") ?? "").Trim().Replace(',', '.');
		if (refAng.Length > 0 && !double.TryParse(refAng, NumberStyles.Float, CultureInfo.InvariantCulture, out _))
		{
			System.Windows.MessageBox.Show("Góc trục chuẩn phải là số (độ) hoặc để trống.", "PCXSEC");
			return;
		}
		string roofSel = Fv("secRoof") ?? "";
		string roofMode = (roofSel.Contains("NÓC GIÓ") ? "VENT" : (roofSel.StartsWith("Ghi đè", StringComparison.Ordinal) ? "GABLE" : "AUTO"));
		string vt = (Fv("secVt") ?? "").Trim().Replace(',', '.');
		if (roofMode != "GABLE")
		{
			if (vt.Length > 0 && !(double.TryParse(vt, NumberStyles.Float, CultureInfo.InvariantCulture, out var vtv) && vtv > 0.0))
			{
				System.Windows.MessageBox.Show("Chiều cao đến đỉnh nóc gió phải là số lớn hơn 0 (hoặc để trống nếu mái không có nóc gió).", "PCXSEC");
				return;
			}
			if (roofMode == "VENT" && vt.Length == 0 &&
				(!SecNum("secVw", "Bề rộng nóc gió nhập tay", true, out _) ||
				 !SecNum("secVh", "Chiều cao tường nóc gió nhập tay", true, out _) ||
				 !SecNum("secVp", "Chiều cao mái nóc gió nhập tay", true, out _)))
			{
				return;
			}
		}
		RegSet("MainRoofD", mrd);
		RegSet("MainRoofDU", Fv("secMrdU"));
		RegSet("XSpkHangD", hang);
		RegSet("XSpkHangDU", Fv("secHangU"));
		RegSet("XSpkDist", sd);
		RegSet("XSpkDistU", Fv("secSdU"));
		RegSet("XSpkBrH", bh);
		RegSet("XSpkBrHU", Fv("secBhU"));
		RegSet("XSpkVisUp", vup);
		RegSet("XSpkVisDn", vdn);
		RegSet("XSpkRefAng", refAng);
		RegSet("XSpkScale", sc);
		// XSpkRoofMode = AUTO (tự nhận diện, mặc định) | GABLE | VENT (ghi đè). XSpkRoofType chỉ là kết quả lần vẽ (LISP ghi), không quyết định kiểu mái.
		RegSet("XSpkRoofMode", roofMode);
		if (roofMode != "GABLE")
		{
			RegSet("XSpkVentTop", vt);
			RegSet("XSpkVentTopU", "mm");
		}
		RegSet("XSpkVentW", (Fv("secVw") ?? "").Trim().Replace(',', '.'));
		RegSet("XSpkVentWU", "mm");
		RegSet("XSpkVentH", (Fv("secVh") ?? "").Trim().Replace(',', '.'));
		RegSet("XSpkVentHU", "mm");
		RegSet("XSpkVentP", (Fv("secVp") ?? "").Trim().Replace(',', '.'));
		RegSet("XSpkVentPU", "mm");
		if (EnsurePcPath())
		{
			string win = "(if *rb:win* *rb:win* (list (car (getvar \"EXTMIN\")) (cadr (getvar \"EXTMIN\")) (car (getvar \"EXTMAX\")) (cadr (getvar \"EXTMAX\"))))";
			Send(FireInit() + "(xsec:defaults)(setq *rb:un* " + Lq("mm") + " *xsec:iu* " + Lq("mm") + " *xsec:h1* " + Lq(h1) + " *xsec:h2* " + Lq(h2) + " *xsec:win* " + win + ")(xsp:exec)(princ))");
		}
	}

	private static void ShowSectionSprinklerSettings()
	{
		paramScope = "xsecspr";
		SpecialSettingsPage("THÔNG SỐ ĐẦU PHUN TRÊN MẶT CẮT", null, SectionSprinklerSettingsBuild, SectionSprinklerSettingsSubmit, ShowSectionSettings, "‹  QUAY LẠI", region: false, runText: "LƯU THÔNG SỐ");
	}

	private static void SectionSprinklerSettingsBuild(StackPanel p)
	{
		BuildingBar(p, ShowSectionSprinklerSettings);
		FireFieldGroup(p, "1  KHOẢNG CÁCH VÀ ỐNG NHÁNH", (StackPanel g) =>
		{
			RegText(g, "secSd", "Khoảng cách tâm đầu phun đến mái (vuông góc mái)", "XSpkDist", "300");
			RegChoice(g, "secSdU", "Đơn vị", "XSpkDistU", new string[3] { "mm", "cm", "m" }, 0);
			RegText(g, "secBh", "Chiều cao ống nhánh DN25 (D32), từ tê đến đầu phun", "XSpkBrH", "25");
			RegChoice(g, "secBhU", "Đơn vị", "XSpkBrHU", new string[3] { "mm", "cm", "m" }, 0);
		});
		FireFieldGroup(p, "2  VISIBILITY VÀ GÓC BLOCK MCDAUPHUN", (StackPanel g) =>
		{
			List<string> states = SectionHeadStates();
			SectionStateField(g, "secVup", "Đầu phun hướng lên", "XSpkVisUp", states);
			SectionStateField(g, "secVdn", "Đầu phun hướng xuống", "XSpkVisDn", states);
			RegText(g, "secRef", "Góc trục chuẩn của block (độ, để trống = tự đo)", "XSpkRefAng", "");
		});
		p.Children.Add(T("Lưu riêng thông số đầu phun; thao tác này không chạy lệnh vẽ mặt cắt.", 10.0, muted, false));
	}

	private static void SectionSprinklerSettingsSubmit()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("PCXSETSPK chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho rồi mở lại.", "PC Tool");
			return;
		}
		if (!SecNum("secSd", "Khoảng cách tâm đầu phun đến mái", true, out var sd) || !SecNum("secBh", "Chiều cao ống nhánh DN25", true, out var bh))
		{
			return;
		}
		string vup = (Fv("secVup") ?? "").Trim();
		string vdn = (Fv("secVdn") ?? "").Trim();
		if (vup.Length > 0 && string.Equals(vup, vdn, StringComparison.OrdinalIgnoreCase))
		{
			System.Windows.MessageBox.Show("Hướng lên và hướng xuống không được chọn cùng một visibility state.", "PCXSETSPK");
			return;
		}
		string refAng = (Fv("secRef") ?? "").Trim().Replace(',', '.');
		if (refAng.Length > 0 && !double.TryParse(refAng, NumberStyles.Float, CultureInfo.InvariantCulture, out _))
		{
			System.Windows.MessageBox.Show("Góc trục chuẩn phải là số (độ) hoặc để trống.", "PCXSETSPK");
			return;
		}
		RegSet("XSpkDist", sd);
		RegSet("XSpkDistU", Fv("secSdU"));
		RegSet("XSpkBrH", bh);
		RegSet("XSpkBrHU", Fv("secBhU"));
		RegSet("XSpkVisUp", vup);
		RegSet("XSpkVisDn", vdn);
		RegSet("XSpkRefAng", refAng);
		System.Windows.MessageBox.Show("Đã lưu thông số đầu phun trên mặt cắt.", "PCXSETSPK");
	}

	// ===== GIAN PHÒNG CÓ TRẦN TRONG NHÀ: vẽ BỔ SUNG vào mặt cắt đã vẽ (PCXSECROOM) =====
	private static void ShowSectionRoomSettings()
	{
		paramScope = "xsecroom";
		SpecialSettingsPage("GIAN PHÒNG CÓ TRẦN TRONG NHÀ (BỔ SUNG VÀO MẶT CẮT)", null, SectionRoomBuild, SectionRoomSubmit, ShowSecGroup, "‹  QUAY LẠI");
	}

	private static void SectionRoomBuild(StackPanel p)
	{
		BuildingBar(p, ShowSectionRoomSettings);
		FireFieldGroup(p, "1  KHAI BÁO GIAN PHÒNG CÓ TRẦN", (StackPanel g) =>
		{
			SectionDimToggle(g, "XSpkCeil", "Có gian phòng có trần trong nhà", "0");
			RegText(g, "secCeilH", "Chiều cao đến TRẦN gian phòng (tính từ sàn)", "XSpkCeilH", "");
			RegChoice(g, "secCeilHU", "Đơn vị", "XSpkCeilHU", new string[3] { "mm", "cm", "m" }, 0);
		});
		FireFieldGroup(p, "2  ĐẦU PHUN DƯỚI TRẦN GIAN PHÒNG (KHAI BÁO RIÊNG)", (StackPanel g) =>
		{
			RegText(g, "secRmSd", "K/c tâm ĐẦU PHUN → TRẦN gian phòng", "XSpkRoomDist", "300");
			RegChoice(g, "secRmSdU", "Đơn vị", "XSpkRoomDistU", new string[3] { "mm", "cm", "m" }, 0);
			RegText(g, "secRmBh", "Chiều dài ống nhánh DN25 (tê → đầu phun)", "XSpkRoomBrH", "25");
			RegChoice(g, "secRmBhU", "Đơn vị", "XSpkRoomBrHU", new string[3] { "mm", "cm", "m" }, 0);
		});
	}

	private static void SectionRoomSubmit()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("Mặt cắt chỉ dùng cho nhà xưởng / kho. Hãy chọn Nhà xưởng hoặc Nhà kho ở thanh Loại hình công trình rồi chạy lại.", "PC Tool");
			return;
		}
		if (RegOr("XSpkCeil", "0") != "1")
		{
			System.Windows.MessageBox.Show("Chưa tích \"Có gian phòng có trần trong nhà\". Tích chọn và khai báo chiều cao đến trần rồi chạy lại.", "PCXSECROOM");
			return;
		}
		if (!SecNum("secCeilH", "Chiều cao đến trần gian phòng", true, out var ceilH))
		{
			return;
		}
		RegSet("XSpkCeilH", ceilH);
		RegSet("XSpkCeilHU", Fv("secCeilHU"));
		if (!SecNum("secRmSd", "Khoảng cách đầu phun → trần", true, out var rmSd))
		{
			return;
		}
		if (!SecNum("secRmBh", "Chiều dài ống nhánh DN25", true, out var rmBh))
		{
			return;
		}
		RegSet("XSpkRoomDist", rmSd);
		RegSet("XSpkRoomDistU", Fv("secRmSdU"));
		RegSet("XSpkRoomBrH", rmBh);
		RegSet("XSpkRoomBrHU", Fv("secRmBhU"));
		if (EnsurePcPath())
		{
			string win = "(if *rb:win* *rb:win* (list (car (getvar \"EXTMIN\")) (cadr (getvar \"EXTMIN\")) (car (getvar \"EXTMAX\")) (cadr (getvar \"EXTMAX\"))))";
			Send(FireInit() + "(if (not (boundp 'xsr:exec)) (princ \"\\nLISP chua co PCXSECROOM - hay nap PC_Xuong.lsp moi.\") (progn (setq *rb:un* " + Lq(RegOr("UI_dim_unit", "mm")) + ") (xsr:exec " + win + ")))(princ))");
		}
	}

	// ===== SƠ ĐỒ NGUYÊN LÝ CHỮA CHÁY (SPISO): khai báo thông số ngay trên giao diện, ghi registry IsoXxx rồi chạy lệnh =====
	private static void ShowIsoSettings()
	{
		paramScope = "iso";
		SpecialSettingsPage("SƠ ĐỒ NGUYÊN LÝ CHỮA CHÁY (SPISO)", null, IsoBuild, IsoSubmit, ShowSprAuto, "‹  QUAY LẠI", region: false);
	}

	private static void ShowIsoSettingsOnly()
	{
		paramScope = "iso";
		SpecialSettingsPage("THÔNG SỐ SƠ ĐỒ NGUYÊN LÝ (SPISOSET)", null, IsoBuildOnly, IsoSaveOnly, ShowSetup, "‹  KHAI BÁO / THIẾT LẬP", region: false, runText: "LƯU THÔNG SỐ");
	}

	public static void OpenIsoSettingsOnly()
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("SPISOSET chỉ dùng cho nhà xưởng / kho. Hãy chọn loại Nhà xưởng / kho rồi mở lại.", "PC Tool");
			return;
		}
		ShowIsoSettingsOnly();
	}

	private static void IsoBuild(StackPanel p)
	{
		IsoBuild(p, settingsOnly: false);
	}

	private static void IsoBuildOnly(StackPanel p)
	{
		IsoBuild(p, settingsOnly: true);
	}

	private static void IsoBuild(StackPanel p, bool settingsOnly)
	{
		BuildingBar(p, settingsOnly ? (Action)ShowIsoSettingsOnly : ShowIsoSettings);
		RegSet("UI_iso_slu", (RegOr("IsoSlopeU", "PCT") == "DEG") ? "độ" : "%");
		FireFieldGroup(p, "1  KIỂU VẼ", (StackPanel g) =>
		{
			RegChoice(g, "isoMode", "Kiểu vẽ", "IsoMode", new string[2] { "2D", "3D" }, 0);
			RegChoice(g, "isoUn", "Đơn vị bản vẽ", "IsoUn", new string[3] { "mm", "cm", "m" }, 0);
		});
		FireFieldGroup(p, "2  ỐNG CHÍNH VÀ ĐẦU PHUN (mm)", (StackPanel g) =>
		{
			RegText(g, "isoZ", "Cao độ ỐNG CHÍNH (mặt phẳng chuẩn, nằm ngang)", "IsoZ", "3500");
			RegText(g, "isoD", "Chiều dài ống từ nhánh tới đầu phun", "IsoD", "300");
			RegText(g, "isoHs", "Tỷ lệ scale đầu phun (0 = theo block đầu phun trên mặt bằng)", "IsoHeadScale", "0");
		});
		FireFieldGroup(p, "3  ỐNG NHÁNH", (StackPanel g) =>
		{
			RegText(g, "isoSlp", "Độ dốc ống nhánh (0 = nằm ngang)", "IsoSlope", "0");
			RegChoice(g, "isoSlU", "Đơn vị độ dốc", "UI_iso_slu", new string[2] { "%", "độ" }, 0);
			g.Children.Add(T("Ống nhánh dốc LÊN theo chiều dài, tính từ chỗ nối ống chính.", 10.0, muted, bold: false));
		});
		FireFieldGroup(p, "4  NÓC GIÓ", (StackPanel g) =>
		{
			RegText(g, "isoVl", "Ống nối dài thêm ở đầu cuối nhánh nằm trong nóc gió (mm)", "IsoVentL", "1000");
			g.Children.Add(T("Vùng nóc gió lấy từ layer NÓC GIÓ đã khai báo. Ngoài nóc gió: đầu cuối nối ống ngắn như các đầu khác.", 10.0, muted, bold: false));
		});
	}

	private static void IsoSubmit()
	{
		IsoSubmit(runAfterSave: true);
	}

	private static void IsoSaveOnly()
	{
		IsoSubmit(runAfterSave: false);
	}

	private static void IsoSubmit(bool runAfterSave)
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("Sơ đồ nguyên lý chỉ dùng cho nhà xưởng / kho. Hãy chọn Nhà xưởng hoặc Nhà kho ở thanh Loại hình công trình rồi chạy lại.", "PC Tool");
			return;
		}
		if (!SecNum("isoZ", "Cao độ ống chính", true, out var z) || !SecNum("isoD", "Chiều dài ống tới đầu phun", false, out var d) || !SecNum("isoHs", "Tỷ lệ scale đầu phun", false, out var hs) || !SecNum("isoSlp", "Độ dốc ống nhánh", false, out var slp) || !SecNum("isoVl", "Ống nối dài trong nóc gió", false, out var vl))
		{
			return;
		}
		bool deg = Fv("isoSlU") == "độ";
		double sv = double.Parse(slp, CultureInfo.InvariantCulture);
		if ((deg && sv >= 60.0) || (!deg && sv >= 173.2))
		{
			System.Windows.MessageBox.Show("Độ dốc ống nhánh phải nhỏ hơn 60 độ (173 %).", "SPISO");
			return;
		}
		RegSet("IsoZ", z);
		RegSet("IsoD", d);
		RegSet("IsoHeadScale", hs);
		RegSet("IsoSlope", slp);
		RegSet("IsoSlopeU", deg ? "DEG" : "PCT");
		RegSet("IsoVentL", vl);
		RegSet("IsoMode", Fv("isoMode"));
		RegSet("IsoUn", Fv("isoUn"));
		RegSet("IsoSet", "1");
		if (runAfterSave)
		{
			RunNative("SPISO");
		}
		else
		{
			status.Text = "Đã lưu thông số SPISO. Chạy SPISO khi muốn vẽ sơ đồ.";
		}
	}

	private static void SectionDimBuild(StackPanel p)
	{
		BuildingBar(p, ShowSectionDimSettings);
		FireFieldGroup(p, "1  NỘI DUNG DIM (PCXSECDIM)", (StackPanel g) =>
		{
			FireToggle(g, "sdCh", "1. Chuỗi ngang: tường - các điểm - tường (mái / từng phòng riêng)", value: true);
			FireChoice(g, "sdW", "Dim theo", new string[3] { "Đầu phun", "Ống chính", "Cả hai" }, 0);
			FireToggle(g, "sdH", "2. Chiều cao: đầu phun mái cao nhất → sàn; phòng: sàn → trần", value: true);
			FireToggle(g, "sdR", "3. Khoảng cách: đầu phun → mái; phòng: trần → đầu phun", value: true);
		});
		FireFieldGroup(p, "2  THIẾT LẬP CHUNG (giống PCDIM)", (StackPanel g) =>
		{
			RegChoice(g, "sdUn", "Đơn vị bản vẽ", "UI_dim_unit", new string[3] { "mm", "cm", "m" }, 0);
			RegText(g, "sdScale", "Tỷ lệ bản vẽ 1 /", "UI_dim_scale", DimScaleText());
		});
	}

	private static void SectionDimSubmit()
	{
		SectionDimRun(Fb("sdCh"), Fb("sdH"), Fb("sdR"), Fv("sdW"), Fv("sdUn"), Fv("sdScale"));
	}

	private static void SectionDimRun(bool ch, bool hh, bool rr, string what, string unit, string scaleText)
	{
		if (pubMode)
		{
			System.Windows.MessageBox.Show("Mặt cắt chỉ dùng cho nhà xưởng / kho. Hãy chọn Nhà xưởng hoặc Nhà kho ở thanh Loại hình công trình rồi chạy lại.", "PC Tool");
			return;
		}
		if (!int.TryParse((scaleText ?? "").Trim(), out var scale) || scale < 1)
		{
			System.Windows.MessageBox.Show("Tỷ lệ bản vẽ phải là số nguyên lớn hơn 0.", "PCXSECDIM");
			return;
		}
		if (!ch && !hh && !rr)
		{
			System.Windows.MessageBox.Show("Chưa tích mục nào để dim.", "PCXSECDIM");
			return;
		}
		if (EnsurePcPath())
		{
			string w = (what == "Ống chính") ? "1" : ((what == "Cả hai") ? "2" : "0");
			RegSet("XSdCh", ch ? "1" : "0");
			RegSet("XSdH", hh ? "1" : "0");
			RegSet("XSdR", rr ? "1" : "0");
			RegSet("XSdW", w);
			string code = FireInit() + "(if (not (boundp 'xsd:run)) (princ \"\\nLISP chua co PCXSECDIM - hay nap PC_Xuong.lsp moi.\") (progn "
				+ "(setq *rb:un* " + Lq(unit) + " *pcd:scale* " + Lq(scale.ToString(CultureInfo.InvariantCulture)) + " *pcui:os* (getvar \"OSMODE\") *pcui:ce* (getvar \"CMDECHO\") *pcui:cl* (getvar \"CLAYER\") *pcui:ds* (getvar \"DIMSTYLE\") *pcui:r* nil) "
				+ "(if (rb:need \"PCXSECDIM - Dim mat cat\" '((\"Wall\" \"L\" \"Layer TUONG BAO\") (\"Apex\" \"L\" \"Layer DINH MAI\"))) "
				+ "(progn (setq *pcui:p1* (getpoint \"\\nQuet chon MAT CAT can dim - goc thu nhat: \")) (if *pcui:p1* (setq *pcui:p2* (getcorner *pcui:p1* \"\\nGoc doi dien: \"))) "
				+ "(if (and *pcui:p1* *pcui:p2*) (setq *pcui:r* (vl-catch-all-apply 'xsd:run (list *pcui:p1* *pcui:p2*))) (princ \"\\nDa huy - khong dim gi.\")) "
				+ "(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil)) (setq *xsec:cw* nil) (pcd:restore *pcui:os* *pcui:ce* *pcui:cl* *pcui:ds*) "
				+ "(if (vl-catch-all-error-p *pcui:r*) (princ (strcat \"\\nLoi: \" (vl-catch-all-error-message *pcui:r*))))))))(princ))";
			Send(code);
		}
	}

	private static void SectionDimClear()
	{
		if (EnsurePcPath())
		{
			Send(FireInit() + "(setq *pcui:p1* (getpoint \"\\nQuet chon MAT CAT can xoa dim - goc thu nhat: \")) (if *pcui:p1* (setq *pcui:p2* (getcorner *pcui:p1* \"\\nGoc doi dien: \"))) "
				+ "(if (and *pcui:p1* *pcui:p2* (setq *pcui:ss* (ssget \"_C\" *pcui:p1* *pcui:p2* '((0 . \"DIMENSION\") (-3 (\"PCXSD\")))))) "
				+ "(progn (rb:ubegin) (setq *pcui:n* (sslength *pcui:ss*)) (repeat *pcui:n* (entdel (ssname *pcui:ss* (setq *pcui:n* (1- *pcui:n*))))) (rb:uend) (princ \"\\nDa xoa dim mat cat trong vung.\")) (princ \"\\nKhong co dim mat cat nao trong vung.\"))(princ))");
		}
	}

	// Ô tích gắn thẳng khóa registry của PCXSECDIM (XSdCh / XSdH / XSdR)
	private static void SectionDimToggle(StackPanel p, string regKey, string label, string defOn = "1")
	{
		System.Windows.Controls.CheckBox cb = new System.Windows.Controls.CheckBox
		{
			Content = label,
			IsChecked = (RegOr(regKey, defOn) == "1"),
			Foreground = muted,
			Margin = new Thickness(2.0, 4.0, 2.0, 4.0)
		};
		cb.Checked += (object s, RoutedEventArgs e) =>
		{
			RegSet(regKey, "1");
		};
		cb.Unchecked += (object s, RoutedEventArgs e) =>
		{
			RegSet(regKey, "0");
		};
		p.Children.Add(cb);
	}

	// Hàng "Dim nhanh mặt cắt" ở khung THAO TÁC, bố cục giống hàng "Vẽ Dim tự động" của mặt bằng
	private static UIElement SectionDimRow()
	{
		string[] opts = new string[3] { "Đầu phun", "Ống chính", "Cả hai" };
		StackPanel text = new StackPanel();
		text.Children.Add(T("Dim nhanh mặt cắt", 12.0, System.Windows.Media.Brushes.White, bold: true));
		text.Children.Add(T("Quét chọn mặt cắt · tỉ lệ dim bên phải", 10.0, muted, bold: false));
		System.Windows.Controls.Button button = new System.Windows.Controls.Button
		{
			Content = text,
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(0.0, 1.0, 0.0, 1.0),
			Padding = new Thickness(8.0, 6.0, 8.0, 6.0),
			HorizontalContentAlignment = System.Windows.HorizontalAlignment.Stretch,
			Cursor = System.Windows.Input.Cursors.Hand
		};
		button.Click += (object s, RoutedEventArgs e) =>
		{
			int w = ((RegGet("XSdW") == "1") ? 1 : ((RegGet("XSdW") == "2") ? 2 : 0));
			SectionDimRun(RegOr("XSdCh", "1") == "1", RegOr("XSdH", "1") == "1", RegOr("XSdR", "1") == "1", opts[w], RegOr("UI_dim_unit", "mm"), DimScaleText());
		};
		System.Windows.Controls.ComboBox cb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = opts,
			SelectedIndex = ((RegGet("XSdW") == "1") ? 1 : ((RegGet("XSdW") == "2") ? 2 : 0)),
			FontSize = 10.0,
			Width = 104.0,
			Margin = new Thickness(0.0, 0.0, 0.0, 3.0),
			ToolTip = "Chuỗi dim ngang lấy theo"
		};
		cb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
		{
			if (cb.SelectedIndex >= 0)
			{
				RegSet("XSdW", cb.SelectedIndex.ToString(CultureInfo.InvariantCulture));
			}
		};
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = DimScaleText(),
			Width = 48.0,
			Padding = new Thickness(3.0),
			Margin = new Thickness(6.0, 0.0, 0.0, 0.0),
			HorizontalContentAlignment = System.Windows.HorizontalAlignment.Center,
			VerticalContentAlignment = VerticalAlignment.Center,
			Background = bg,
			Foreground = System.Windows.Media.Brushes.White,
			CaretBrush = System.Windows.Media.Brushes.White,
			BorderBrush = lineBr,
			ToolTip = "Tỷ lệ DIM 1 : N (dùng chung với mục Dim)"
		};
		tb.PreviewTextInput += (object s, System.Windows.Input.TextCompositionEventArgs e) =>
		{
			e.Handled = e.Text.Any((char ch) => !char.IsDigit(ch));
		};
		tb.TextChanged += (object s, TextChangedEventArgs e) =>
		{
			RegSet("UI_dim_scale", tb.Text.Trim());
		};
		StackPanel scaleRow = new StackPanel
		{
			Orientation = System.Windows.Controls.Orientation.Horizontal,
			HorizontalAlignment = System.Windows.HorizontalAlignment.Right
		};
		scaleRow.Children.Add(T("Tỉ lệ dim 1 :", 10.0, muted, bold: false));
		scaleRow.Children.Add(tb);
		StackPanel side = new StackPanel
		{
			VerticalAlignment = VerticalAlignment.Center,
			Margin = new Thickness(8.0, 3.0, 8.0, 3.0)
		};
		side.Children.Add(cb);
		side.Children.Add(scaleRow);
		Border sideBox = new Border
		{
			Background = panel,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(0.0, 1.0, 1.0, 1.0),
			Child = side
		};
		Grid grid = new Grid();
		grid.ColumnDefinitions.Add(new ColumnDefinition());
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = GridLength.Auto
		});
		Grid.SetColumn(button, 0);
		Grid.SetColumn(sideBox, 1);
		grid.Children.Add(button);
		grid.Children.Add(sideBox);
		return new Border
		{
			BorderBrush = red,
			BorderThickness = new Thickness(4.0, 0.0, 0.0, 0.0),
			Margin = new Thickness(0.0, 0.0, 0.0, 6.0),
			Child = grid
		};
	}

	private static void ShowSectionSettings()
	{
		paramScope = "xsec";
		SpecialSettingsPage("VẼ NHANH MẶT CẮT NHÀ XƯỞNG / KHO", null, SectionBuild, SectionSubmit, ShowSecGroup, "‹  QUAY LẠI");
	}

	private static void ShowSectionDimSettings()
	{
		paramScope = "xsecdim";
		SpecialSettingsPage("DIM NHANH MẶT CẮT", null, SectionDimBuild, SectionDimSubmit, null, null, region: false);
	}

	private static void ShowSprinkler()
	{
		SysPage("A  HỆ THỐNG CHỮA CHÁY · PCCC", building: true, () =>
		{
			ShowSectionTable("PCCC");
		}, (StackPanel d) =>
		{
			d.Children.Add(DesignBtn("Hệ thống chữa cháy tự động", null, () =>
			{
				ShowSprAuto();
			}));
			d.Children.Add(DesignBtn("Vẽ bình chữa cháy", null, () =>
			{
				ShowFireSettings("extinguisher");
			}));
		});
	}

	private static void ShowSprAuto()
	{
		SysPage("HỆ THỐNG CHỮA CHÁY TỰ ĐỘNG", building: true, null, (StackPanel d) =>
		{
			d.Children.Add(DesignBtn("Vẽ nhanh hệ thống", null, () =>
			{
				ShowFireSettings("sprinkler_all");
			}));
			d.Children.Add(DesignBtn("Vẽ từng bước", null, () =>
			{
				ShowSprStep();
			}));
			if (!pubMode)
			{
				d.Children.Add(DesignBtn("Vẽ nhanh mặt cắt", null, () =>
				{
					ShowSecGroup();
				}));
				d.Children.Add(DesignBtn("Vẽ sơ đồ nguyên lý chữa cháy", null, () =>
				{
					ShowIsoSettings();
				}));
			}
		}, () =>
		{
			ShowSprinkler();
		});
	}

	private static void ShowSprStep()
	{
		SysPage("VẼ TỪNG BƯỚC", building: true, null, (StackPanel d) =>
		{
			d.Children.Add(DesignBtn("Vẽ đầu phun", null, () =>
			{
				ShowFireSettings("sprinkler");
			}));
			d.Children.Add(DesignBtn("Vẽ ống", null, () =>
			{
				ShowFireSettings("pipes");
			}));
			d.Children.Add(DesignBtn("Đổi loại đầu phun", null, () =>
			{
				ShowFireSettings("spkswap");
			}));
		}, () =>
		{
			ShowSprAuto();
		});
	}

	private static void ShowSecGroup()
	{
		SysPage("VẼ NHANH MẶT CẮT", building: true, null, (StackPanel d) =>
		{
			d.Children.Add(DesignBtn("Vẽ nhanh mặt cắt", null, () =>
			{
				ShowSectionSettings();
			}));
			d.Children.Add(DesignBtn("Bổ sung gian phòng có trần trong hạng mục", null, () =>
			{
				ShowSectionRoomSettings();
			}));
		}, () =>
		{
			ShowSprAuto();
		});
	}

	private static UIElement QuickBtn(string title, string sub, Action a)
	{
		System.Windows.Controls.Button button = Action(title);
		System.Windows.Media.Brush dark = new SolidColorBrush(System.Windows.Media.Color.FromRgb(5, 22, 29));
		StackPanel stackPanel = new StackPanel();
		TextBlock textBlock = T(title, 13.0, dark, bold: true);
		textBlock.HorizontalAlignment = System.Windows.HorizontalAlignment.Center;
		stackPanel.Children.Add(textBlock);
		if (!string.IsNullOrEmpty(sub))
		{
			TextBlock textBlock2 = T(sub, 10.0, dark, bold: false);
			textBlock2.HorizontalAlignment = System.Windows.HorizontalAlignment.Center;
			stackPanel.Children.Add(textBlock2);
		}
		button.Content = stackPanel;
		button.Margin = new Thickness(0.0, 0.0, 0.0, 10.0);
		button.Click += (object s, RoutedEventArgs e) =>
		{
			a();
		};
		return button;
	}

	private static void ShowFire()
	{
		SysPage("B  HỆ THỐNG BÁO CHÁY · PCBC", building: true, () =>
		{
			ShowSectionTable("PCBC");
		}, (StackPanel d) =>
		{
			d.Children.Add(QuickBtn("VẼ NHANH HỆ THỐNG BÁO CHÁY", "đầu báo + chuông/đèn/nút ấn + dây nối", () =>
			{
				ShowFireSettings("quick");
			}));
			d.Children.Add(DesignBtn("1. Vẽ đầu báo", "mái phẳng / mái dốc · đầu khói / nhiệt / beam", () =>
			{
				ShowDetector();
			}));
			d.Children.Add(DesignBtn("2. Chuông · đèn · nút ấn", null, () =>
			{
				ShowFireSettings("door");
			}));
			d.Children.Add(DesignBtn("3. Dây nối đầu báo", null, () =>
			{
				ShowFireSettings("wire");
			}));
			d.Children.Add(DesignBtn("4. Đèn báo phòng + dây arc", null, () =>
			{
				ShowFireSettings("room");
			}));
		});
	}

	private static string DetectorId(string roof, string type)
	{
		if (type.IndexOf("beam", StringComparison.OrdinalIgnoreCase) >= 0)
		{
			return "beam";
		}
		string text = ((type.IndexOf("nhiệt", StringComparison.OrdinalIgnoreCase) >= 0) ? "heat_" : "smoke_");
		return text + ((roof.IndexOf("dốc", StringComparison.OrdinalIgnoreCase) >= 0) ? "slope" : "flat");
	}

	private static void ShowDetector()
	{
		tableMode = false;
		string[] roofs = new string[2] { "Mái phẳng", "Mái dốc" };
		string[] types = new string[3] { "Đầu báo khói", "Đầu báo nhiệt", "Đầu báo beam" };
		int ri = Array.IndexOf(roofs, RegOr("UI_det_roof", roofs[0]));
		int ti = Array.IndexOf(types, RegOr("UI_det_type", types[0]));
		System.Windows.Controls.ComboBox roofCb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = roofs,
			SelectedIndex = ((ri >= 0) ? ri : 0),
			MinWidth = 120.0
		};
		System.Windows.Controls.ComboBox typeCb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = types,
			SelectedIndex = ((ti >= 0) ? ti : 0),
			MinWidth = 120.0
		};
		StackPanel root = new StackPanel();
		BuildingBar(root, null);
		DimSection pick = DimGroup("LOẠI MÁI VÀ LOẠI ĐẦU BÁO", startOpen: true);
		AddField(pick.Body, "Loại đầu báo sử dụng", typeCb);
		AddField(pick.Body, "Loại mái sử dụng", roofCb);
		root.Children.Add(pick.View);
		StackPanel dyn = new StackPanel();
		root.Children.Add(dyn);
		Action rebuild = () =>
		{
			string id = DetectorId(Convert.ToString(roofCb.SelectedItem), Convert.ToString(typeCb.SelectedItem));
			roofCb.IsEnabled = id != "beam";
			firePageId = id;
			paramScope = id;
			ResetFields();
			dyn.Children.Clear();
			StackPanel pars = new StackPanel();
			FireBuilder(id)(pars);
			dyn.Children.Add(pars);
			StackPanel ops = FixedDimGroup("THAO TÁC", RegionPicker(), ScaleBox());
			System.Windows.Controls.Button run = Action("CHẠY CHỨC NĂNG");
			run.Click += (object s, RoutedEventArgs e) =>
			{
				TrackedRun(() =>
				{
					FireSubmit(id);
				});
			};
			ops.Children.Add(run);
			AddSysTools(ops, id);
			dyn.Children.Add(Card(ops));
		};
		rebuild();
		roofCb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
		{
			if (roofCb.SelectedItem != null)
			{
				RegSet("UI_det_roof", roofCb.SelectedItem.ToString());
				rebuild();
			}
		};
		typeCb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
		{
			if (typeCb.SelectedItem != null)
			{
				RegSet("UI_det_type", typeCb.SelectedItem.ToString());
				rebuild();
			}
		};
		host.Content = PageB("A  VẼ ĐẦU BÁO", root, () =>
		{
			ShowFire();
		}, null);
	}

	private static void ShowExit()
	{
		SysPage("C  ĐÈN EXIT / SỰ CỐ · PCEX", building: true, () =>
		{
			ShowSectionTable("PCEX");
		}, (StackPanel d) =>
		{
			d.Children.Add(DesignBtn("Vẽ đèn exit", "lối thoát / mũi tên / 2 mũi tên", () =>
			{
				ShowExitSettings("EXIT");
			}));
			d.Children.Add(DesignBtn("Vẽ đèn sự cố", null, () =>
			{
				ShowExitSettings("EMG");
			}));
			d.Children.Add(DesignBtn("Vẽ đèn exit + sự cố", "chạy cả hai một lượt", () =>
			{
				ShowExitSettings("BOTH");
			}));
		});
	}

	private static string Fv(string key)
	{
		if (!fireFields.TryGetValue(key, out var value))
		{
			return "";
		}
		if (value is System.Windows.Controls.TextBox textBox)
		{
			return textBox.Text;
		}
		if (!(value is System.Windows.Controls.ComboBox { SelectedItem: not null } comboBox))
		{
			return "";
		}
		return comboBox.SelectedItem.ToString();
	}

	private static string Lq(string x)
	{
		return "\"" + (x ?? "").Replace("\\", "\\\\").Replace("\"", "\\\"") + "\"";
	}

	private static void AddField(StackPanel p, string label, System.Windows.Controls.Control c)
	{
		p.Children.Add(tableMode ? TableRow(label, c) : DimField(label, c));
	}

	private static UIElement TableRow(string label, System.Windows.Controls.Control c)
	{
		Grid grid = new Grid();
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(1.0, GridUnitType.Star)
		});
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = new GridLength(150.0)
		});
		TextBlock textBlock = T(label, 11.0, System.Windows.Media.Brushes.White, bold: false);
		textBlock.VerticalAlignment = VerticalAlignment.Center;
		grid.Children.Add(textBlock);
		c.VerticalAlignment = VerticalAlignment.Center;
		Border border = new Border();
		border.BorderBrush = lineBr;
		border.BorderThickness = new Thickness(1.0, 0.0, 0.0, 0.0);
		border.Padding = new Thickness(6.0, 1.0, 2.0, 1.0);
		border.Child = c;
		Border element = border;
		Grid.SetColumn(element, 1);
		grid.Children.Add(element);
		Border border2 = new Border();
		border2.BorderBrush = lineBr;
		border2.BorderThickness = new Thickness(0.0, 0.0, 0.0, 1.0);
		border2.Padding = new Thickness(6.0, 2.0, 2.0, 2.0);
		border2.Child = grid;
		return border2;
	}

	private static void FireText(StackPanel p, string key, string label, string value)
	{
		string pk = PKey(key);
		string text = ((pk == null) ? "" : RegGet(pk));
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = ((text.Length > 0) ? text : value),
			Padding = new Thickness(4.0),
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White,
			MinWidth = 85.0
		};
		if (pk != null)
		{
			tb.TextChanged += (object s, TextChangedEventArgs e) =>
			{
				RegSet(pk, tb.Text.Trim());
			};
		}
		fireFields[key] = tb;
		AddField(p, label, tb);
	}

	private static void FireChoice(StackPanel p, string key, string label, string[] options, int selected)
	{
		string pk = PKey(key);
		string text = ((pk == null) ? "" : RegGet(pk));
		int num = ((text.Length > 0) ? Array.IndexOf(options, text) : (-1));
		System.Windows.Controls.ComboBox cb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = options,
			SelectedIndex = ((num >= 0) ? num : selected),
			MinWidth = 100.0
		};
		if (pk != null)
		{
			cb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
			{
				if (cb.SelectedItem != null)
				{
					RegSet(pk, cb.SelectedItem.ToString());
				}
			};
		}
		fireFields[key] = cb;
		AddField(p, label, cb);
	}

	private static void FireToggle(StackPanel p, string key, string label, bool value)
	{
		string pk = PKey(key);
		string text = ((pk == null) ? "" : RegGet(pk));
		bool value2 = ((text.Length > 0) ? (text == "1") : value);
		System.Windows.Controls.CheckBox checkBox = new System.Windows.Controls.CheckBox();
		checkBox.IsChecked = value2;
		checkBox.Foreground = muted;
		checkBox.Margin = new Thickness(2.0, 4.0, 2.0, 4.0);
		System.Windows.Controls.CheckBox checkBox2 = checkBox;
		if (!tableMode)
		{
			checkBox2.Content = label;
		}
		else
		{
			checkBox2.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		}
		if (pk != null)
		{
			checkBox2.Checked += (object s, RoutedEventArgs e) =>
			{
				RegSet(pk, "1");
			};
			checkBox2.Unchecked += (object s, RoutedEventArgs e) =>
			{
				RegSet(pk, "0");
			};
		}
		fireFields[key] = checkBox2;
		p.Children.Add(tableMode ? TableRow(label, checkBox2) : checkBox2);
	}

	private static bool Fb(string key)
	{
		if (fireFields[key] is System.Windows.Controls.CheckBox { IsChecked: var isChecked })
		{
			return isChecked == true;
		}
		return false;
	}

	private static void FireFieldGroup(StackPanel content, string title, Action<StackPanel> fill)
	{
		if (tableMode)
		{
			TextBlock textBlock = T(title, 11.0, teal, bold: true);
			textBlock.Margin = new Thickness(2.0, 8.0, 2.0, 3.0);
			content.Children.Add(textBlock);
			StackPanel stackPanel = new StackPanel();
			fill(stackPanel);
			content.Children.Add(new Border
			{
				BorderBrush = lineBr,
				BorderThickness = new Thickness(1.0, 1.0, 1.0, 0.0),
				Child = stackPanel
			});
		}
		else
		{
			DimSection dimSection = DimGroup(title, startOpen: true);
			fill(dimSection.Body);
			content.Children.Add(dimSection.View);
		}
	}

	private static UIElement FireChild(StackPanel p, string title, string sub, string id)
	{
		UIElement uIElement = NavRow(title, sub, () =>
		{
			ShowFireSettings(id);
		});
		p.Children.Add(uIElement);
		return uIElement;
	}

	private static void FireArea(StackPanel p, string target)
	{
		StackPanel stackPanel = new StackPanel();
		stackPanel.Orientation = System.Windows.Controls.Orientation.Horizontal;
		stackPanel.Margin = new Thickness(0.0, 4.0, 0.0, 7.0);
		StackPanel stackPanel2 = stackPanel;
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = "CHỌN VÙNG / POLYLINE";
		button.Background = panel;
		button.Foreground = teal;
		button.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		button.Padding = new Thickness(8.0, 6.0, 8.0, 6.0);
		button.Margin = new Thickness(0.0, 0.0, 7.0, 0.0);
		System.Windows.Controls.Button button2 = button;
		button2.Click += (object s, RoutedEventArgs e) =>
		{
			if (EnsurePcPath())
			{
				Send("(progn " + LoadPcModules() + "(setq *rb:win* (rb:pickwin) *bm:win* *rb:win*))");
				status.Text = "Chọn hai góc vùng trong AutoCAD, hoặc gõ P để chọn polyline chứa vùng vẽ. Bấm TOÀN BẢN VẼ để bỏ giới hạn.";
			}
		};
		System.Windows.Controls.Button button3 = new System.Windows.Controls.Button();
		button3.Content = "TOÀN BẢN VẼ";
		button3.Background = panel;
		button3.Foreground = muted;
		button3.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		button3.Padding = new Thickness(8.0, 6.0, 8.0, 6.0);
		System.Windows.Controls.Button button4 = button3;
		button4.Click += (object s, RoutedEventArgs e) =>
		{
			if (EnsurePcPath())
			{
				Send("(progn " + LoadPcModules() + "(setq *rb:win* nil *bm:win* nil *pc:bnd* nil))");
				status.Text = "Đã bỏ vùng chọn / polyline chứa vùng vẽ: chạy trên toàn bản vẽ.";
			}
		};
		stackPanel2.Children.Add(button2);
		stackPanel2.Children.Add(button4);
		p.Children.Add(stackPanel2);
	}

	private static string FireInit()
	{
		return "(progn " + LoadPcModules() + "(kb:load) ";
	}

	private static double FireNum(string key)
	{
		if (!double.TryParse(Fv(key).Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out var result))
		{
			return double.NaN;
		}
		return result;
	}

	private static bool FireValidate(string id)
	{
		foreach (KeyValuePair<string, System.Windows.Controls.Control> fireField in fireFields)
		{
			if (fireField.Value is System.Windows.Controls.TextBox textBox && !double.TryParse(textBox.Text.Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out var _))
			{
				System.Windows.MessageBox.Show("Giá trị \"" + fireField.Key + "\" phải là số hợp lệ.", "PC Báo cháy");
				return false;
			}
		}
		bool num;
		if (id.StartsWith("smoke"))
		{
			if (FireNum("mx") <= 0.0 || FireNum("wall") <= 0.0 || FireNum("step") <= 0.0 || FireNum("rw") < 0.0 || (id == "smoke_flat" && FireNum("far") <= 0.0))
			{
				System.Windows.MessageBox.Show("Khoảng cách phải lớn hơn 0; bội số làm tròn phải dương và độ rộng nhọn không âm.", "PC Báo cháy");
				return false;
			}
			if (id == "smoke_slope" && (FireNum("dmin") < 0.0 || FireNum("dmax") < FireNum("dmin")))
			{
				System.Windows.MessageBox.Show("Khoảng cách đến đỉnh mái chưa hợp lệ.", "PC Báo cháy");
				return false;
			}
		}
		else if (id.StartsWith("heat"))
		{
			if (FireNum("mx") <= 0.0 || FireNum("wall") <= 0.0 || FireNum("far") <= 0.0 || FireNum("step") <= 0.0 || FireNum("rw") < 0.0 || FireNum("red") < 0.0 || FireNum("red") >= 100.0 || FireNum("mx") * 1000.0 < FireNum("step"))
			{
				System.Windows.MessageBox.Show("Kiểm tra khoảng cách, bội số làm tròn và tỷ lệ giảm dầm (0 đến dưới 100%).", "PC Báo cháy");
				return false;
			}
			if (id == "heat_slope" && (FireNum("dmin") < 0.0 || FireNum("dmax") < FireNum("dmin")))
			{
				System.Windows.MessageBox.Show("Khoảng cách đến đỉnh mái chưa hợp lệ.", "PC Báo cháy");
				return false;
			}
		}
		else
		{
			if (id == "beam")
			{
				if (FireNum("maxlen") <= 0.0 || FireNum("ridge") < 0.0 || FireNum("gap") < 0.0 || FireNum("offset") < 0.0)
				{
					System.Windows.MessageBox.Show("Chiều dài beam phải dương; nhọn, khe hở và khoảng lùi không được âm.", "PC Báo cháy");
					return false;
				}
				if (!Fv("case").StartsWith("1.2"))
				{
					if (!(FireNum("mx") <= 0.0))
					{
						num = FireNum("wall") <= 0.0;
						goto IL_039c;
					}
				}
				else if (!(FireNum("height") <= 0.0) && !(FireNum("pct") <= 0.0))
				{
					num = FireNum("pctw") <= 0.0;
					goto IL_039c;
				}
				goto IL_03a1;
			}
			if (id == "door")
			{
				if (FireNum("cols") < 1.0 || FireNum("offset") < 0.0 || FireNum("gap") < 0.0 || (Fb("supplement") && (FireNum("maxspace") <= 0.0 || FireNum("walloffset") < 0.0)))
				{
					System.Windows.MessageBox.Show("Số cột phải từ 1; khoảng lùi không âm và khoảng cách bổ sung dọc tường phải dương.", "PC Báo cháy");
					return false;
				}
			}
			else if (FireNum("area") <= 0.0 || FireNum("count") < 1.0 || FireNum("tolerance") < 1.0 || FireNum("tolerance") > 100.0 || FireNum("radius") < 0.0 || (Fb("tech") && FireNum("ext") <= 0.0))
			{
				System.Windows.MessageBox.Show("Diện tích/số lượng phải dương, dung sai từ 1–100%, bán kính bo góc không âm và dây kéo dài dương khi bật hộp kỹ thuật.", "PC Báo cháy");
				return false;
			}
		}
		goto IL_04ec;
		IL_04ec:
		return true;
		IL_039c:
		if (num)
		{
			goto IL_03a1;
		}
		goto IL_04ec;
		IL_03a1:
		System.Windows.MessageBox.Show("Thông số khoảng cách hoặc chiều cao / tỷ lệ lắp đặt chưa hợp lệ.", "PC Báo cháy");
		return false;
	}

	private static void FireSubmit(string id)
	{
		if (id == "room")
		{
			RoomSubmit();
		}
		else
		{
			if (!FireValidate(id) || !EnsurePcPath())
			{
				return;
			}
			string text = FireInit();
			if (id.StartsWith("smoke"))
			{
				string text2 = ((id == "smoke_slope") ? "SLOPE" : "FLAT");
				string x;
				if (Fv("direction") == "Dọc")
				{
					x = "Doc";
				}
				else
				{
					x = ((Fv("direction") == "Chọn 2 điểm") ? "Chon" : "Ngang");
				}
				string x2;
				if (Fv("side") == "Trái / Trên")
				{
					x2 = "L";
				}
				else
				{
					x2 = ((Fv("side") == "Phải / Dưới") ? "R" : "A");
				}
				string text3 = text;
				text = text3 + "(rb:defaults)(setq *rb:mode* " + Lq(text2) + " *rb:blkname* (rb:regr \"DBlk\") *rb:blk* (rb:findblk *rb:blkname*)" + PubLisp() + " *rb:un* " + Lq(Fv("unit")) + " *rb:d* " + Lq(x) + " *rb:stps* " + Lq(Fv("step")) + " *rb:del* \"" + (Fb("delete") ? "1" : "0") + "\")";
				string[] array = new string[3] { "mx", "wall", "rw" };
				foreach (string text4 in array)
				{
					string text5 = text;
					text = text5 + "(rb:dset " + Lq(text4) + " " + Lq(Fv(text4)) + ")";
				}
				if (text2 == "FLAT")
				{
					text = text + "(rb:dset \"far\" " + Lq(Fv("far")) + ")";
				}
				else
				{
					string text6 = text;
					text = text6 + "(rb:dset \"dmin\" " + Lq(Fv("dmin")) + ")(rb:dset \"dmax\" " + Lq(Fv("dmax")) + ")(rb:dset \"side\" " + Lq(x2) + ")";
				}
				text += "(setq *rb:mx* (rb:num (rb:dget \"mx\")) *rb:stp* (rb:num *rb:stps*) *rb:wallm* (rb:num (rb:dget \"wall\")) *rb:rwm* (rb:num (rb:dget \"rw\")) *rb:farm* (if (rb:dget \"far\") (rb:num (rb:dget \"far\")) 1.0) *rb:dminm* (if (rb:dget \"dmin\") (rb:num (rb:dget \"dmin\")) 0.5) *rb:dmaxm* (if (rb:dget \"dmax\") (rb:num (rb:dget \"dmax\")) 1.5)) (rb:run)";
			}
			else if (id.StartsWith("heat"))
			{
				string x3 = ((id == "heat_slope") ? "SLOPE" : "FLAT");
				string x4;
				if (Fv("direction") == "Dọc")
				{
					x4 = "Doc";
				}
				else
				{
					x4 = ((Fv("direction") == "Chọn 2 điểm") ? "Chon" : "Ngang");
				}
				string x5;
				if (Fv("side") == "Trái / Trên")
				{
					x5 = "L";
				}
				else
				{
					x5 = ((Fv("side") == "Phải / Dưới") ? "R" : "A");
				}
				string text7 = text;
				text = text7 + "(hd:defaults)(hd:s \"mode\" " + Lq(x3) + ")(hd:s \"un\" " + Lq(Fv("unit")) + ")(hd:s \"dir\" " + Lq(x4) + ")(hd:s \"mx\" " + Lq(Fv("mx")) + ")(hd:s \"wall\" " + Lq(Fv("wall")) + ")(hd:s \"far\" " + Lq(Fv("far")) + ")(hd:s \"rw\" " + Lq(Fv("rw")) + ")(hd:s \"deep\" \"" + (Fb("deep") ? "1" : "0") + "\")(hd:s \"red\" " + Lq(Fv("red")) + ")(hd:s \"dmin\" " + Lq(Fv("dmin")) + ")(hd:s \"dmax\" " + Lq(Fv("dmax")) + ")(hd:s \"side\" " + Lq(x5) + ")(hd:s \"stp\" " + Lq(Fv("step")) + ")(hd:s \"del\" \"" + (Fb("delete") ? "1" : "0") + "\")(setq *rb:un* " + Lq(Fv("unit")) + " *rb:d* " + Lq(x4) + " *hd:mxm* (rb:num (hd:g \"mx\")) *hd:wallm* (rb:num (hd:g \"wall\")) *hd:farm* (rb:num (hd:g \"far\")) *hd:rwm* (rb:num (hd:g \"rw\")) *hd:redm* (rb:num (hd:g \"red\")) *hd:dminm* (rb:num (hd:g \"dmin\")) *hd:dmaxm* (rb:num (hd:g \"dmax\")) *hd:stpm* (rb:num (hd:g \"stp\")))(hd:load)(hd:run)";
			}
			else if (id == "beam")
			{
				string x6 = Fv("unit");
				string text8 = Fv("case");
				string x7;
				if (Fv("direction") == "Ngang")
				{
					x7 = "Ngang";
				}
				else if (Fv("direction") == "Dọc")
				{
					x7 = "Doc";
				}
				else
				{
					x7 = ((Fv("direction") == "Chọn 2 điểm") ? "Chon" : "Auto");
				}
				string text9 = text;
				text = text9 + "(bm:defaults)(bm:s \"un\" " + Lq(x6) + ")(bm:s \"dir\" " + Lq(x7) + ")(bm:s \"case\" " + Lq(text8.StartsWith("1.2") ? "2" : "1") + ")(bm:s \"mx\" " + Lq(Fv("mx")) + ")(bm:s \"wall\" " + Lq(Fv("wall")) + ")(bm:s \"rw\" " + Lq(Fv("ridge")) + ")(bm:s \"maxl\" " + Lq(Fv("maxlen")) + ")(bm:s \"h\" " + Lq(Fv("height")) + ")(bm:s \"pct\" " + Lq(Fv("pct")) + ")(bm:s \"pctw\" " + Lq(Fv("pctw")) + ")(bm:s \"gap\" " + Lq(Fv("gap")) + ")(bm:s \"off\" " + Lq(Fv("offset")) + ")(bm:s \"del\" \"" + (Fb("delete") ? "1" : "0") + "\")(setq *bm:mx* (if (= (bm:g \"case\") \"2\") (* (rb:num (bm:g \"h\")) (/ (rb:num (bm:g \"pct\")) 100.0)) (rb:num (bm:g \"mx\"))) *bm:wl* (if (= (bm:g \"case\") \"2\") (* (rb:num (bm:g \"h\")) (/ (rb:num (bm:g \"pctw\")) 100.0)) (rb:num (bm:g \"wall\"))))(bm:run)";
			}
			else if (id == "door")
			{
				string x8;
				if (Fv("corner") == "Dưới trái")
				{
					x8 = "BL";
				}
				else if (Fv("corner") == "Trên phải")
				{
					x8 = "TR";
				}
				else if (Fv("corner") == "Trên trái")
				{
					x8 = "TL";
				}
				else
				{
					x8 = ((Fv("corner") == "Tự động") ? "AUTO" : "BR");
				}
				string text10 = text;
				text = text10 + "(dr:defaults)(setq *dr:blks* (dr:loadblks \"DrBlks\") *dr:sblks* (dr:loadblks \"DrSup\") *dr:oblks* (dr:loadblks \"DrOut\") *dr:cols* " + Lq(Fv("cols")) + " *dr:off* " + Lq(Fv("offset")) + " *dr:gap* " + Lq(Fv("gap")) + " *dr:corner* " + Lq(x8) + " *dr:skip* \"" + (Fb("skip") ? "1" : "0") + "\" *dr:del* \"" + (Fb("delete") ? "1" : "0") + "\" *dr:sup* \"" + (Fb("supplement") ? "1" : "0") + "\" *dr:max* " + Lq(Fv("maxspace")) + " *dr:sin* " + Lq(Fv("walloffset")) + " *dr:rot* \"" + (Fb("rotate") ? "1" : "0") + "\" *rb:un* " + Lq(Fv("unit")) + ")(dr:run)";
			}
			else
			{
				string x9 = ((Fv("turn") == "Phải") ? "R" : "L");
				string x10 = ((Fv("order") == "Từ dưới lên") ? "U" : "D");
				string x11;
				if (Fv("techside") == "Trên")
				{
					x11 = "U";
				}
				else if (Fv("techside") == "Trái")
				{
					x11 = "L";
				}
				else
				{
					x11 = ((Fv("techside") == "Phải") ? "R" : "D");
				}
				string text11 = text;
				text = text11 + "(wr:defaults)(setq" + PubLisp() + " *wr:un* " + Lq(Fv("unit")) + " *wr:area* " + Lq(Fv("area")) + " *wr:cnt* " + Lq(Fv("count")) + " *wr:tol* " + Lq(Fv("tolerance")) + " *wr:turn* " + Lq(x9) + " *wr:ord* " + Lq(x10) + " *wr:lbl* \"" + (Fb("labels") ? "1" : "0") + "\" *wr:prad* " + Lq(Fv("radius")) + " *wr:tech* \"" + (Fb("tech") ? "1" : "0") + "\" *wr:side* " + Lq(x11) + " *wr:ext* " + Lq(Fv("ext")) + " *wr:eol* \"" + (Fb("eol") ? "1" : "0") + "\" *wr:hd* (if (= " + Lq(Fv("detectmode")) + " \"Tự nhận diện\") (wr:autodet) (wr:pickhd)) *wr:pbt* (wr:pbfromreg))(if (and *wr:hd* (>= (length *wr:hd*) 2)) (wr:draw *wr:hd*) (princ \"\\nChon/nhan dien it nhat 2 dau bao de noi day.\"))";
			}
			Send(text + "(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))(princ))");
		}
	}

	private static bool QuickValidate()
	{
		if (!Fb("qdet") && !Fb("qdoor") && !Fb("qwire") && !Fb("qroom"))
		{
			System.Windows.MessageBox.Show("Chọn ít nhất một bước để chạy nhanh.", "PC Báo cháy");
			return false;
		}
		if (!string.IsNullOrWhiteSpace(Fv("qscale")) && (!double.TryParse(Fv("qscale").Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out var result) || result < 0.0))
		{
			System.Windows.MessageBox.Show("Tỷ lệ bản vẽ phải là số không âm; nhập 0 để giữ nguyên tỷ lệ block mẫu.", "PC Báo cháy");
			return false;
		}
		if (Fb("qwire"))
		{
			string[] array = new string[4] { "qarea", "qcount", "qtol", "qradius" };
			foreach (string key in array)
			{
				if (!double.TryParse(Fv(key).Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out result))
				{
					System.Windows.MessageBox.Show("Thông số dây nối phải là số hợp lệ.", "PC Báo cháy");
					return false;
				}
			}
			if (double.Parse(Fv("qarea").Replace(',', '.'), CultureInfo.InvariantCulture) <= 0.0 || double.Parse(Fv("qcount").Replace(',', '.'), CultureInfo.InvariantCulture) < 1.0 || double.Parse(Fv("qtol").Replace(',', '.'), CultureInfo.InvariantCulture) < 1.0 || double.Parse(Fv("qtol").Replace(',', '.'), CultureInfo.InvariantCulture) > 100.0 || double.Parse(Fv("qradius").Replace(',', '.'), CultureInfo.InvariantCulture) < 0.0)
			{
				System.Windows.MessageBox.Show("Kiểm tra diện tích, số lượng, dung sai và bán kính dây.", "PC Báo cháy");
				return false;
			}
		}
		if (Fb("qwire") && Fb("qtech") && (!double.TryParse(Fv("qext").Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out result) || result <= 0.0))
		{
			System.Windows.MessageBox.Show("Đoạn dây kéo dài từ hộp kỹ thuật phải lớn hơn 0.", "PC Báo cháy");
			return false;
		}
		return true;
	}

	private static void QuickSubmit()
	{
		if (QuickValidate() && EnsurePcPath())
		{
			string text = Fv("qdettype");
			bool flag = Fv("qroof") == "Mái dốc";
			string text2 = ((text == "Beam") ? "BEAM" : (((text == "Nhiệt") ? "H" : "S") + (flag ? "SLOPE" : "FLAT")));
			string x;
			if (Fv("qside") == "Trên")
			{
				x = "U";
			}
			else if (Fv("qside") == "Trái")
			{
				x = "L";
			}
			else
			{
				x = ((Fv("qside") == "Phải") ? "R" : "D");
			}
			string x2 = ((Fv("qturn") == "Phải") ? "R" : "L");
			string x3 = ((Fv("qorder") == "Dưới lên") ? "U" : "D");
			string text3 = "(setq *pcui:spec* nil) ";
			if (Fb("qdet"))
			{
				if (text2.StartsWith("S"))
				{
					text3 += "(setq *pcui:spec* (append *pcui:spec* '((\"DBlk\" \"B\" \"Block DAU BAO KHOI\") " + (!pubMode && RegGet("XKAuto") == "1" ? "(\"XuongWall|KhoWall\" \"LANY\" \"Layer TUONG XUONG hoac TUONG KHO\")" : "(\"Wall|RoomWall\" \"LANY\" \"Layer TUONG BAO hoac TUONG PHONG\")") + "))) ";
				}
				else
				{
					text3 = ((!text2.StartsWith("H")) ? (text3 + "(setq *pcui:spec* (append *pcui:spec* '((\"BmBlk\" \"B\" \"Block DAU BEAM (dynamic)\") " + (!pubMode && RegGet("XKAuto") == "1" ? "(\"XuongWall|KhoWall\" \"LANY\" \"Layer TUONG XUONG hoac TUONG KHO\")" : "(\"Wall|RoomWall\" \"LANY\" \"Layer TUONG BAO hoac TUONG PHONG\")") + "))) ") : (text3 + "(setq *pcui:spec* (append *pcui:spec* '((\"HBlk\" \"B\" \"Block DAU BAO NHIET\") " + (!pubMode && RegGet("XKAuto") == "1" ? "(\"XuongWall|KhoWall\" \"LANY\" \"Layer TUONG XUONG hoac TUONG KHO\")" : "(\"Wall|RoomWall\" \"LANY\" \"Layer TUONG BAO hoac TUONG PHONG\")") + "))) "));
				}
			}
			if (Fb("qdoor"))
			{
				text3 += "(setq *pcui:spec* (append *pcui:spec* '((\"Door\" \"L\" \"Layer CUA\") (\"DrBlks\" \"BL\" \"Cum chuong/den/nut an\")))) ";
			}
			if (Fb("qwire"))
			{
				text3 += "(setq *pcui:spec* (append *pcui:spec* '((\"DBlk|HBlk\" \"BANY\" \"Block DAU BAO (khoi hoac nhiet)\")))) ";
			}
			if (Fb("qwire") && pubMode)
			{
				text3 += "(setq *pcui:spec* (append *pcui:spec* '((\"RoomWall\" \"L\" \"Layer TUONG PHONG (nha cong cong)\")))) ";
			}
			if (Fb("qroom"))
			{
				text3 += "(setq *pcui:spec* (append *pcui:spec* '((\"RoomDoor\" \"L\" \"Layer CUA PHONG\") (\"RoomLamp\" \"B\" \"Block DEN BAO PHONG\") (\"RoomWall\" \"L\" \"Layer TUONG PHONG\")))) ";
			}
			string text4 = "(setq *pcui:errs* (rb:chkall *pcui:spec*)) (if *pcui:errs* (progn (princ \"\\nChua du khai bao cho Ve nhanh:\") (foreach *pcui:e* *pcui:errs* (princ (strcat \"\\n - \" *pcui:e*))) (princ \"\\nHay khai bao block/layer truoc trong bo PC.\")) (progn (setq *bm:win* *rb:win*" + PubLisp() + " *wr:tech* \"" + (Fb("qtech") ? "1" : "0") + "\" *wr:side* " + Lq(x) + " *wr:ext* " + Lq(Fv("qext")) + " *wr:eol* \"" + (Fb("qeol") ? "1" : "0") + "\" *rb:un* " + Lq(Fv("qunit")) + " *wr:un* " + Lq(Fv("qunit")) + " *wr:area* " + Lq(Fv("qarea")) + " *wr:cnt* " + Lq(Fv("qcount")) + " *wr:tol* " + Lq(Fv("qtol")) + " *wr:turn* " + Lq(x2) + " *wr:ord* " + Lq(x3) + " *wr:lbl* \"" + (Fb("qlabel") ? "1" : "0") + "\" *wr:prad* " + Lq(Fv("qradius")) + " *qd:p* nil) (qd:defaults) (qd:s \"kdet\" \"" + (Fb("qdet") ? "1" : "0") + "\") (qd:s \"det\" " + Lq(text2) + ") (qd:s \"kdoor\" \"" + (Fb("qdoor") ? "1" : "0") + "\") (qd:s \"kwire\" \"" + (Fb("qwire") ? "1" : "0") + "\") (qd:s \"scale\" " + Lq(Fv("qscale")) + ") (qd:s \"dmax\" " + Lq(Fv("qdmax")) + ") (qd:applyscale) ";
			if (Fb("qdet"))
			{
				text4 += "(qd:guard \"Dau bao\" '(lambda () (cond ((= (qd:g \"det\") \"SFLAT\") (qd:smoke \"FLAT\")) ((= (qd:g \"det\") \"SSLOPE\") (qd:smoke \"SLOPE\")) ((= (qd:g \"det\") \"HFLAT\") (qd:heat \"FLAT\")) ((= (qd:g \"det\") \"HSLOPE\") (qd:heat \"SLOPE\")) (T (qd:beam))))) ";
			}
			if (Fb("qdoor"))
			{
				text4 += "(qd:guard \"Chuong den nut an\" '(lambda () (qd:door))) ";
			}
			if (Fb("qwire"))
			{
				text4 += "(qd:guard \"Day noi\" '(lambda () (qd:wire))) ";
			}
			if (Fb("qroom"))
			{
				text4 = text4 + "(rl:defaults) (setq *rb:un* " + Lq(Fv("qunit")) + ") (qd:guard \"Den bao phong\" '(lambda () (qd:room))) ";
			}
			text4 += "(princ \"\\n== VE NHANH hoan tat ==\"))) (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))(princ))";
			Send(FireInit() + text3 + text4);
		}
	}

	private static void ParamLink(string key, string label, string title, StackPanel hidden)
	{
		System.Windows.Controls.CheckBox cb = fireFields[key] as System.Windows.Controls.CheckBox;
		if (cb == null)
		{
			return;
		}
		cb.Content = new TextBlock
		{
			Text = label,
			Foreground = warn,
			TextDecorations = TextDecorations.Underline,
			ToolTip = "Nhấp đúp để chỉnh thông số"
		};
		cb.PreviewMouseLeftButtonDown += (object s, System.Windows.Input.MouseButtonEventArgs e) =>
		{
			if (e.ClickCount == 2)
			{
				e.Handled = true;
				cb.IsChecked = cb.IsChecked != true;
				ShowParamDialog(title, hidden);
			}
		};
	}

	private static void ShowParamDialog(string title, StackPanel content)
	{
		System.Windows.Window w = new System.Windows.Window
		{
			Title = title,
			Width = 420.0,
			SizeToContent = SizeToContent.Height,
			WindowStartupLocation = WindowStartupLocation.CenterScreen,
			Background = bg,
			ResizeMode = ResizeMode.NoResize,
			FontFamily = new System.Windows.Media.FontFamily("Segoe UI")
		};
		try
		{
			if (window != null && window.IsVisible)
			{
				w.Owner = window;
			}
		}
		catch
		{
		}
		StackPanel root = new StackPanel();
		root.Margin = new Thickness(12.0);
		root.Children.Add(content);
		System.Windows.Controls.Button ok = Action("OK");
		ok.HorizontalAlignment = System.Windows.HorizontalAlignment.Right;
		ok.Margin = new Thickness(0.0, 8.0, 0.0, 0.0);
		ok.Click += (object s, RoutedEventArgs e) =>
		{
			w.Close();
		};
		root.Children.Add(ok);
		w.Content = root;
		w.Closed += (object s, EventArgs e) =>
		{
			root.Children.Remove(content);
			w.Content = null;
		};
		w.ShowDialog();
	}

	private static void QuickBuildFull(StackPanel p)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "1  ĐẦU BÁO", (StackPanel g) =>
		{
			FireToggle(g, "qdet", "Bố trí đầu báo", value: true);
			FireChoice(g, "qdettype", "Loại đầu báo", new string[3] { "Khói", "Nhiệt", "Beam" }, 0);
			FireChoice(g, "qroof", "Loại mái", new string[2] { "Mái phẳng", "Mái dốc" }, 0);
			System.Windows.Controls.ComboBox dtBox = fireFields["qdettype"] as System.Windows.Controls.ComboBox;
			System.Windows.Controls.ComboBox roofBox = fireFields["qroof"] as System.Windows.Controls.ComboBox;
			dtBox.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
			{
				roofBox.IsEnabled = Convert.ToString(dtBox.SelectedItem) != "Beam";
			};
			roofBox.IsEnabled = Convert.ToString(dtBox.SelectedItem) != "Beam";
		});
		FireFieldGroup(p, "2  THIẾT BỊ TẠI CỬA", (StackPanel g) =>
		{
			FireToggle(g, "qdoor", "Bố trí chuông, đèn, nút ấn", value: true);
		});
		FireFieldGroup(p, "3  ĐI DÂY VÀ THIẾT BỊ CUỐI KÊNH", (StackPanel g) =>
		{
			FireToggle(g, "qwire", "Nối dây theo đầu báo trong vùng", value: true);
			FireChoice(g, "qunit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireText(g, "qarea", "Diện tích tối đa mỗi vòng (m²)", "2000");
			FireText(g, "qcount", "Số đầu báo tối đa mỗi vòng", "40");
			FireText(g, "qtol", "Dung sai gom hàng (%)", "35");
			FireChoice(g, "qturn", "Hướng vòng chữ U", new string[2] { "Trái", "Phải" }, 0);
			FireChoice(g, "qorder", "Thứ tự hàng", new string[2] { "Trên xuống", "Dưới lên" }, 0);
			FireToggle(g, "qlabel", "Ghi nhãn vòng dây", value: true);
			FireText(g, "qradius", "Bán kính bo dây nút ấn", "0");
			FireToggle(g, "qtech", "Bố trí hộp kỹ thuật và đoạn dây kéo dài", value: true);
			FireChoice(g, "qside", "Cạnh tường đặt hộp kỹ thuật", new string[4] { "Dưới", "Trên", "Trái", "Phải" }, 0);
			FireText(g, "qext", "Chiều dài dây kéo dài (m)", "5");
			FireToggle(g, "qeol", "Đặt điện trở cuối kênh", value: true);
		});
		FireFieldGroup(p, "4  ĐÈN BÁO PHÒNG", (StackPanel g) =>
		{
			FireToggle(g, "qroom", "Đèn báo phòng + dây arc (chạy sau dây nối)", value: false);
		});
		FireFieldGroup(p, "5  VÙNG VẼ VÀ TỶ LỆ", (StackPanel g) =>
		{
			FireText(g, "qscale", "Tỷ lệ block 1 : (để trống/0 để giữ nguyên)", "");
			FireText(g, "qdmax", "Khoảng cách tối đa chuông/nút ấn dọc tường (m)", "45");
		});
	}

	private static void QuickBuild(StackPanel p)
	{
		if (tableMode)
		{
			QuickBuildFull(p);
			return;
		}
		BuildingBar(p, null);
		StackPanel top = new StackPanel();
		FireToggle(top, "qdet", "Bố trí đầu báo", value: true);
		FireChoice(top, "qdettype", "Loại đầu báo", new string[3] { "Khói", "Nhiệt", "Beam" }, 0);
		FireChoice(top, "qroof", "Loại mái", new string[2] { "Mái phẳng", "Mái dốc" }, 0);
		System.Windows.Controls.ComboBox dtBox = fireFields["qdettype"] as System.Windows.Controls.ComboBox;
		System.Windows.Controls.ComboBox roofBox = fireFields["qroof"] as System.Windows.Controls.ComboBox;
		dtBox.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
		{
			roofBox.IsEnabled = Convert.ToString(dtBox.SelectedItem) != "Beam";
		};
		roofBox.IsEnabled = Convert.ToString(dtBox.SelectedItem) != "Beam";
		FireToggle(top, "qdoor", "Bố trí chuông, đèn, nút ấn", value: true);
		FireText(top, "qdmax", "Khoảng cách tối đa chuông/nút ấn dọc tường (m)", "45");
		p.Children.Add(Card(top));
		StackPanel wireHid = new StackPanel();
		FireChoice(wireHid, "qunit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
		FireText(wireHid, "qarea", "Diện tích tối đa mỗi vòng (m²)", "2000");
		FireText(wireHid, "qcount", "Số đầu báo tối đa mỗi vòng", "40");
		FireText(wireHid, "qtol", "Dung sai gom hàng (%)", "35");
		FireChoice(wireHid, "qturn", "Hướng vòng chữ U", new string[2] { "Trái", "Phải" }, 0);
		FireChoice(wireHid, "qorder", "Thứ tự hàng", new string[2] { "Trên xuống", "Dưới lên" }, 0);
		FireText(wireHid, "qradius", "Bán kính bo dây nút ấn", "0");
		StackPanel techHid = new StackPanel();
		FireChoice(techHid, "qside", "Cạnh tường đặt hộp kỹ thuật", new string[4] { "Dưới", "Trên", "Trái", "Phải" }, 0);
		FireText(techHid, "qext", "Chiều dài dây kéo dài (m)", "5");
		FireFieldGroup(p, "3  ĐI DÂY VÀ THIẾT BỊ CUỐI KÊNH", (StackPanel g) =>
		{
			FireToggle(g, "qwire", "Nối dây theo đầu báo trong vùng", value: true);
			ParamLink("qwire", "Nối dây theo đầu báo trong vùng", "Thông số nối dây", wireHid);
			FireToggle(g, "qlabel", "Ghi nhãn vòng dây", value: true);
			FireToggle(g, "qtech", "Bố trí hộp kỹ thuật và đoạn dây kéo dài", value: true);
			ParamLink("qtech", "Bố trí hộp kỹ thuật và đoạn dây kéo dài", "Hộp kỹ thuật và dây kéo dài", techHid);
			FireToggle(g, "qeol", "Đặt điện trở cuối kênh", value: true);
			FireToggle(g, "qroom", "Đèn báo phòng + dây arc (chạy sau dây nối)", value: false);
		});
	}

	private static void ShowQuick()
	{
		FireSettingsPage("quick", "A  VẼ NHANH HỆ THỐNG BÁO CHÁY", QuickBuild);
	}

	private static void FireSettingsPage(string id, string title, Action<StackPanel> build)
	{
		firePageId = id;
		paramScope = id;
		tableMode = false;
		ResetFields();
		StackPanel stackPanel = new StackPanel();
		build(stackPanel);
		StackPanel stackPanel2 = FixedDimGroup("THAO TÁC", RegionPicker(), ScaleBox());
		System.Windows.Controls.Button button = Action("CHẠY CHỨC NĂNG");
		button.Click += (object s, RoutedEventArgs e) =>
		{
			TrackedRun(() =>
			{
				if (id == "quick")
				{
					QuickSubmit();
				}
				else
				{
					FireSubmit(id);
				}
			});
		};
		stackPanel2.Children.Add(button);
		AddSysTools(stackPanel2, id);
		stackPanel.Children.Add(Card(stackPanel2));
		Grid grid = new Grid();
		grid.RowDefinitions.Add(new RowDefinition
		{
			Height = GridLength.Auto
		});
		grid.RowDefinitions.Add(new RowDefinition());
		StackPanel stackPanel3 = new StackPanel();
		stackPanel3.Margin = new Thickness(2.0, 0.0, 2.0, 8.0);
		StackPanel stackPanel4 = stackPanel3;
		System.Windows.Controls.Button button2 = new System.Windows.Controls.Button();
		button2.Content = "‹  QUAY LẠI";
		button2.Background = panel;
		button2.Foreground = teal;
		button2.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		button2.Padding = new Thickness(10.0, 6.0, 10.0, 6.0);
		button2.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		button2.Margin = new Thickness(0.0, 0.0, 0.0, 8.0);
		System.Windows.Controls.Button button3 = button2;
		button3.Click += (object s, RoutedEventArgs e) =>
		{
			ShowFire();
		};
		stackPanel4.Children.Add(BackRow(button3));
		stackPanel4.Children.Add(T(title, 17.0, teal, bold: true));
		grid.Children.Add(stackPanel4);
		ScrollViewer scrollViewer = new ScrollViewer();
		scrollViewer.Content = stackPanel;
		scrollViewer.VerticalScrollBarVisibility = ScrollBarVisibility.Auto;
		ScrollViewer element = scrollViewer;
		Grid.SetRow(element, 1);
		grid.Children.Add(element);
		host.Content = grid;
	}

	private static void SpecialSettingsPage(string title, string area, Action<StackPanel> build, Action run, Action backAct = null, string backText = null, bool region = true, string runText = "CHẠY CHỨC NĂNG")
	{
		tableMode = false;
		ResetFields();
		StackPanel stackPanel = new StackPanel();
		build(stackPanel);
		StackPanel stackPanel2 = (region ? FixedDimGroup("THAO TÁC", RegionPicker(), ScaleBox()) : FixedDimGroup("THAO TÁC"));
		System.Windows.Controls.Button button = Action(runText);
		button.Click += (object s, RoutedEventArgs e) =>
		{
			TrackedRun(run);
		};
		stackPanel2.Children.Add(button);
		AddSysTools(stackPanel2, paramScope);
		stackPanel2.Children.Add(T("Giao diện gửi tham số trực tiếp đến hàm Lisp, không mở DCL.", 10.0, muted, bold: false));
		stackPanel.Children.Add(Card(stackPanel2));
		Grid grid = new Grid();
		grid.RowDefinitions.Add(new RowDefinition
		{
			Height = GridLength.Auto
		});
		grid.RowDefinitions.Add(new RowDefinition());
		StackPanel stackPanel3 = new StackPanel();
		stackPanel3.Margin = new Thickness(2.0, 0.0, 2.0, 8.0);
		StackPanel stackPanel4 = stackPanel3;
		System.Windows.Controls.Button button2 = new System.Windows.Controls.Button();
		button2.Content = backText ?? "‹  QUAY LẠI HỆ CHỮA CHÁY";
		button2.Background = panel;
		button2.Foreground = teal;
		button2.BorderBrush = new SolidColorBrush(System.Windows.Media.Color.FromRgb(59, 85, 108));
		button2.Padding = new Thickness(10.0, 6.0, 10.0, 6.0);
		button2.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		button2.Margin = new Thickness(0.0, 0.0, 0.0, 8.0);
		System.Windows.Controls.Button button3 = button2;
		button3.Click += (object s, RoutedEventArgs e) =>
		{
			if (backAct != null)
			{
				backAct();
			}
			else
			{
				ShowSprinkler();
			}
		};
		stackPanel4.Children.Add(BackRow(button3));
		stackPanel4.Children.Add(T(title, 17.0, teal, bold: true));
		grid.Children.Add(stackPanel4);
		ScrollViewer scrollViewer = new ScrollViewer();
		scrollViewer.Content = stackPanel;
		scrollViewer.VerticalScrollBarVisibility = ScrollBarVisibility.Auto;
		ScrollViewer element = scrollViewer;
		Grid.SetRow(element, 1);
		grid.Children.Add(element);
		host.Content = grid;
	}

	private static string[] SysPool(string scope)
	{
		if (scope == "exit")
		{
			return new string[2] { "exit", "emg" };
		}
		if (scope == "spk" || scope == "ext")
		{
			return new string[3] { "spk", "spkw", "spkbm" };
		}
		if (scope != null && scope.StartsWith("smoke"))
		{
			return new string[3] { "smoke", "apx", "smbm" };
		}
		if (scope != null && scope.StartsWith("heat"))
		{
			return new string[2] { "heat", "apx" };
		}
		if (scope == "beam")
		{
			return new string[1] { "beam" };
		}
		if (scope == "door")
		{
			return new string[1] { "btn" };
		}
		return new string[6] { "smoke", "heat", "beam", "apx", "smbm", "btn" };
	}

	private static void TrackedRun(Action run)
	{
		Send("(setq *pcui:sb* (entlast))(princ)");
		run();
		Send("(progn (setq *pcui:new* nil *pcui:se* (if *pcui:sb* (entnext *pcui:sb*) (entnext))) (while *pcui:se* (if (entget *pcui:se*) (setq *pcui:new* (cons (cdr (assoc 5 (entget *pcui:se*))) *pcui:new*))) (setq *pcui:se* (entnext *pcui:se*))) (if *pcui:new* (setq *pcui:syslast* *pcui:new*)) (princ))");
	}

	private static void AddSysTools(StackPanel box, string scope)
	{
		if (scope != null && scope.StartsWith("xsec"))
		{
			if (scope == "xsecdim")
			{
				box.Children.Add(DeleteBtn("Xóa Dim mặt cắt", "Quét chọn mặt cắt, xóa các dim do PCXSECDIM vẽ", SectionDimClear));
			}
			else
			{
				box.Children.Add(SectionDimRow());
				box.Children.Add(DeleteBtn("Xóa Dim", "Quét chọn mặt cắt, xóa các dim do PCXSECDIM vẽ", SectionDimClear));
				box.Children.Add(DeleteBtn("Xóa hệ thống vừa vẽ", "Xóa các đối tượng của lần chạy gần nhất", SysUndo));
			}
			return;
		}
		string[] pool = SysPool(scope);
		box.Children.Add(DimAutoRow(pool));
		box.Children.Add(DeleteBtn("Xóa Dim", "Xóa các dim của lần vẽ dim gần nhất", () =>
		{
			DimUndo_Click(null, null);
		}));
		box.Children.Add(DeleteBtn("Xóa hệ thống vừa vẽ", "Xóa các đối tượng của lần chạy gần nhất", SysUndo));
	}

	private static UIElement RegionPicker()
	{
		System.Windows.Controls.Button btn = new System.Windows.Controls.Button
		{
			Background = panel,
			Foreground = teal,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0),
			FontSize = 11.0,
			FontWeight = FontWeights.SemiBold,
			Padding = new Thickness(8.0, 3.0, 8.0, 3.0),
			Cursor = System.Windows.Input.Cursors.Hand,
			ToolTip = "Vùng chạy chung cho CHẠY CHỨC NĂNG và Vẽ Dim tự động"
		};
		System.Windows.Controls.Button quick = new System.Windows.Controls.Button
		{
			Background = panel,
			Foreground = teal,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0),
			FontSize = 11.0,
			FontWeight = FontWeights.SemiBold,
			Padding = new Thickness(8.0, 3.0, 8.0, 3.0),
			Margin = new Thickness(6.0, 0.0, 0.0, 0.0),
			Cursor = System.Windows.Input.Cursors.Hand
		};
		Action refresh = () =>
		{
			btn.Content = "Vùng: " + areaText + "  ▾";
			btn.Foreground = (areaPicked ? teal : red);
			bool isPoly = areaText.IndexOf("Polyline", StringComparison.OrdinalIgnoreCase) >= 0;
			bool isAll = areaText.IndexOf("Toàn", StringComparison.OrdinalIgnoreCase) >= 0;
			quick.Visibility = (isAll ? Visibility.Collapsed : Visibility.Visible);
			quick.Content = (isPoly ? "Chọn nhanh" : "Quét nhanh");
			quick.ToolTip = (isPoly ? "Chọn nhanh lại polyline khu vực (bấm là chọn ngay, không qua menu)" : "Quét nhanh lại vùng bằng 2 góc (bấm là quét ngay, không qua menu)");
		};
		Action<string, string> pick = (string msg, string area) =>
		{
			if (EnsurePcPath())
			{
				Send("(progn " + LoadPcModules() + "(setq *rb:win* (rb:pickwin) *bm:win* *rb:win*))");
				if (status != null)
				{
					status.Text = msg;
				}
				areaPicked = true;
				SetArea(area);
				refresh();
			}
		};
		System.Windows.Controls.ContextMenu menu = new System.Windows.Controls.ContextMenu();
		System.Windows.Controls.MenuItem mi1 = new System.Windows.Controls.MenuItem
		{
			Header = "Quét chọn vùng (2 góc)"
		};
		mi1.Click += (object s, RoutedEventArgs e) =>
		{
			pick("Chọn hai góc vùng trong AutoCAD.", "Vùng quét chọn");
		};
		System.Windows.Controls.MenuItem mi2 = new System.Windows.Controls.MenuItem
		{
			Header = "Chọn polyline khu vực"
		};
		mi2.Click += (object s, RoutedEventArgs e) =>
		{
			pick("Gõ P rồi chọn polyline chứa vùng vẽ trong AutoCAD.", "Polyline khu vực");
		};
		System.Windows.Controls.MenuItem mi3 = new System.Windows.Controls.MenuItem
		{
			Header = "Toàn bản vẽ"
		};
		mi3.Click += (object s, RoutedEventArgs e) =>
		{
			if (EnsurePcPath())
			{
				Send("(progn " + LoadPcModules() + "(setq *rb:win* nil *bm:win* nil *pc:bnd* nil))");
				if (status != null)
				{
					status.Text = "Đã bỏ vùng chọn: chạy trên toàn bản vẽ.";
				}
				areaPicked = true;
				SetArea("Toàn bản vẽ");
				refresh();
			}
		};
		menu.Items.Add(mi1);
		menu.Items.Add(mi2);
		menu.Items.Add(mi3);
		btn.ContextMenu = menu;
		btn.Click += (object s, RoutedEventArgs e) =>
		{
			menu.PlacementTarget = btn;
			menu.Placement = System.Windows.Controls.Primitives.PlacementMode.Bottom;
			menu.IsOpen = true;
		};
		quick.Click += (object s, RoutedEventArgs e) =>
		{
			if (!EnsurePcPath())
			{
				return;
			}
			if (areaText.IndexOf("Polyline", StringComparison.OrdinalIgnoreCase) >= 0)
			{
				Send("(progn " + LoadPcModules() + "(setq *pcq:r* (pc:pickbnd)) (if *pcq:r* (setq *rb:win* *pcq:r* *bm:win* *pcq:r*)) (princ))");
				if (status != null)
				{
					status.Text = "Chọn polyline chứa vùng vẽ trong AutoCAD.";
				}
			}
			else
			{
				Send("(progn " + LoadPcModules() + "(setq *pcq:p1* (getpoint \"\\nQuet nhanh vung - goc thu nhat: \")) (if *pcq:p1* (setq *pcq:p2* (getcorner *pcq:p1* \"\\nGoc doi dien: \"))) (if (and *pcq:p1* *pcq:p2*) (progn (setq *pcq:p1* (trans *pcq:p1* 1 0) *pcq:p2* (trans *pcq:p2* 1 0) *pc:bnd* nil *rb:win* (list (min (car *pcq:p1*) (car *pcq:p2*)) (min (cadr *pcq:p1*) (cadr *pcq:p2*)) (max (car *pcq:p1*) (car *pcq:p2*)) (max (cadr *pcq:p1*) (cadr *pcq:p2*))) *bm:win* *rb:win*))) (setq *pcq:p1* nil *pcq:p2* nil) (princ))");
				if (status != null)
				{
					status.Text = "Quét chọn hai góc vùng trong AutoCAD.";
				}
			}
			areaPicked = true;
			refresh();
		};
		refresh();
		StackPanel wrap = new StackPanel
		{
			Orientation = System.Windows.Controls.Orientation.Horizontal
		};
		wrap.Children.Add(btn);
		wrap.Children.Add(quick);
		return wrap;
	}

	private static UIElement ScaleBox()
	{
		string text = RegGet("DScale");
		if (text.Length == 0)
		{
			text = "100";
		}
		string last = text;
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = text,
			Width = 56.0,
			Padding = new Thickness(3.0),
			HorizontalContentAlignment = System.Windows.HorizontalAlignment.Center,
			VerticalContentAlignment = VerticalAlignment.Center,
			Background = bg,
			Foreground = System.Windows.Media.Brushes.White,
			CaretBrush = System.Windows.Media.Brushes.White,
			BorderBrush = lineBr,
			ToolTip = "Tỷ lệ VẼ 1 : N (trống / 0 = giữ scale block mẫu)"
		};
		tb.PreviewTextInput += (object s, System.Windows.Input.TextCompositionEventArgs e) =>
		{
			e.Handled = e.Text.Any((char c) => !char.IsDigit(c));
		};
		Action commit = () =>
		{
			if (tb.Text.Trim() != last)
			{
				last = tb.Text.Trim();
				ApplyScale(last);
			}
		};
		tb.LostKeyboardFocus += (object s, KeyboardFocusChangedEventArgs e) =>
		{
			commit();
		};
		tb.KeyDown += (object s, System.Windows.Input.KeyEventArgs e) =>
		{
			if (e.Key == Key.Return)
			{
				commit();
			}
		};
		StackPanel stackPanel = new StackPanel
		{
			Orientation = System.Windows.Controls.Orientation.Horizontal,
			VerticalAlignment = VerticalAlignment.Center
		};
		stackPanel.Children.Add(T("Tỉ lệ 1 :", 11.0, muted, bold: false));
		tb.Margin = new Thickness(6.0, 0.0, 0.0, 0.0);
		stackPanel.Children.Add(tb);
		return stackPanel;
	}

	private static UIElement DimAutoRow(string[] pool)
	{
		bool hasSel = pool.Contains("btn") && pool.Any((string id) => id == "smoke" || id == "heat" || id == "beam");
		StackPanel stackPanel = new StackPanel();
		stackPanel.Children.Add(T("Vẽ Dim tự động", 12.0, System.Windows.Media.Brushes.White, bold: true));
		stackPanel.Children.Add(T("Theo vùng ở trên · tỉ lệ dim bên phải", 10.0, muted, bold: false));
		System.Windows.Controls.Button button = new System.Windows.Controls.Button();
		button.Content = stackPanel;
		button.Background = panel;
		button.Foreground = System.Windows.Media.Brushes.White;
		button.BorderBrush = lineBr;
		button.BorderThickness = new Thickness(0.0, 1.0, 0.0, 1.0);
		button.Padding = new Thickness(8.0, 6.0, 8.0, 6.0);
		button.HorizontalContentAlignment = System.Windows.HorizontalAlignment.Stretch;
		button.Cursor = System.Windows.Input.Cursors.Hand;
		button.Click += (object s, RoutedEventArgs e) =>
		{
			string[] runPool = pool;
			string[] force = null;
			if (hasSel)
			{
				string sel = RegOr("UI_dim_bcsel", "Cả 2");
				if (sel == "Đầu báo")
				{
					runPool = pool.Where((string id) => id != "btn").ToArray();
				}
				else if (sel == "Nút ấn")
				{
					runPool = new string[1] { "btn" };
					force = runPool;
				}
				else
				{
					force = new string[1] { "btn" };
				}
			}
			DimRunIds(runPool, true, force);
		};
		string[] opts = new string[3] { "Mặc định", "Ngoài tường", "Trong tường" };
		int idx = Array.IndexOf(opts, RegOr("UI_dim_pos", "Mặc định"));
		System.Windows.Controls.ComboBox cb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = opts,
			SelectedIndex = ((idx >= 0) ? idx : 0),
			FontSize = 10.0,
			Width = 104.0,
			Margin = new Thickness(0.0, 0.0, 0.0, 3.0),
			ToolTip = "Vị trí dim so với tường (dùng chung với mục Dim)"
		};
		cb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
		{
			if (cb.SelectedItem != null)
			{
				RegSet("UI_dim_pos", cb.SelectedItem.ToString());
			}
		};
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = DimScaleText(),
			Width = 48.0,
			Padding = new Thickness(3.0),
			HorizontalContentAlignment = System.Windows.HorizontalAlignment.Center,
			VerticalContentAlignment = VerticalAlignment.Center,
			Background = bg,
			Foreground = System.Windows.Media.Brushes.White,
			CaretBrush = System.Windows.Media.Brushes.White,
			BorderBrush = lineBr,
			ToolTip = "Tỷ lệ DIM 1 : N (có thể khác tỉ lệ vẽ; dùng chung với mục Dim)"
		};
		tb.PreviewTextInput += (object s, System.Windows.Input.TextCompositionEventArgs e) =>
		{
			e.Handled = e.Text.Any((char c) => !char.IsDigit(c));
		};
		tb.TextChanged += (object s, TextChangedEventArgs e) =>
		{
			RegSet("UI_dim_scale", tb.Text.Trim());
		};
		StackPanel stackPanel3 = new StackPanel
		{
			Orientation = System.Windows.Controls.Orientation.Horizontal,
			HorizontalAlignment = System.Windows.HorizontalAlignment.Right
		};
		stackPanel3.Children.Add(T("Tỉ lệ dim 1 :", 10.0, muted, bold: false));
		tb.Margin = new Thickness(6.0, 0.0, 0.0, 0.0);
		stackPanel3.Children.Add(tb);
		StackPanel stackPanel2 = new StackPanel
		{
			VerticalAlignment = VerticalAlignment.Center,
			Margin = new Thickness(8.0, 3.0, 8.0, 3.0)
		};
		if (hasSel)
		{
			string[] selOpts = new string[3] { "Đầu báo", "Nút ấn", "Cả 2" };
			int selIdx = Array.IndexOf(selOpts, RegOr("UI_dim_bcsel", "Cả 2"));
			System.Windows.Controls.ComboBox selCb = new System.Windows.Controls.ComboBox
			{
				ItemsSource = selOpts,
				SelectedIndex = ((selIdx >= 0) ? selIdx : 2),
				FontSize = 10.0,
				Width = 104.0,
				Margin = new Thickness(0.0, 0.0, 0.0, 3.0),
				ToolTip = "Đối tượng dim: đầu báo, nút ấn hoặc cả hai"
			};
			selCb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
			{
				if (selCb.SelectedItem != null)
				{
					RegSet("UI_dim_bcsel", selCb.SelectedItem.ToString());
				}
			};
			stackPanel2.Children.Add(selCb);
		}
		stackPanel2.Children.Add(cb);
		stackPanel2.Children.Add(stackPanel3);
		Border border = new Border
		{
			Background = panel,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(0.0, 1.0, 1.0, 1.0),
			Child = stackPanel2
		};
		Grid grid = new Grid();
		grid.ColumnDefinitions.Add(new ColumnDefinition());
		grid.ColumnDefinitions.Add(new ColumnDefinition
		{
			Width = GridLength.Auto
		});
		Grid.SetColumn(button, 0);
		Grid.SetColumn(border, 1);
		grid.Children.Add(button);
		grid.Children.Add(border);
		return new Border
		{
			BorderBrush = red,
			BorderThickness = new Thickness(4.0, 0.0, 0.0, 0.0),
			Margin = new Thickness(0.0, 0.0, 0.0, 6.0),
			Child = grid
		};
	}

	private static void SysUndo()
	{
		Send("(if *pcui:syslast* (progn (setq *pcui:sn* 0) (rb:ubegin) (foreach *pcui:sh* *pcui:syslast* (if (setq *pcui:se* (handent *pcui:sh*)) (if (entget *pcui:se*) (progn (entdel *pcui:se*) (setq *pcui:sn* (1+ *pcui:sn*)))))) (rb:uend) (setq *pcui:syslast* nil) (princ (strcat \"\\nDa xoa \" (itoa *pcui:sn*) \" doi tuong cua lan ve gan nhat.\"))) (princ \"\\nKhong co lan ve nao gan day de xoa.\"))");
	}

	private static bool SprinklerValidate(bool combo)
	{
		if (!double.TryParse(Fv("sprMx").Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out var result) || result <= 0.0 || !double.TryParse(Fv("sprStep").Replace(',', '.'), NumberStyles.Number, CultureInfo.InvariantCulture, out result) || result <= 0.0)
		{
			System.Windows.MessageBox.Show("Khoảng cách rải và bội số làm tròn phải là số lớn hơn 0.", "PCCC");
			return false;
		}
		return true;
	}

	private static void SprinklerSubmit(bool combo)
	{
		if (SprinklerValidate(combo) && EnsurePcPath())
		{
			bool flag = Fv("sprType") != "Hướng xuống";
			string text = (flag ? "UP" : "DN");
			string text2 = (flag ? "BlkUp" : "BlkDn");
			string x;
			if (pubMode)
			{
				if (Fv("sprPStep") == "2. Rải đầu phun trong các phòng")
				{
					x = "ROOM";
				}
				else
				{
					x = ((Fv("sprPStep") == "Cả hai bước (1 + 2)") ? "ALL" : "HALL");
				}
			}
			else
			{
				x = "ALL";
			}
			string x2;
			if (pubMode)
			{
				x2 = "Congcong";
			}
			else
			{
				x2 = ((Fv("sprZone") == "Kho") ? "Kho" : "Xuong");
			}
			string x3;
			if (Fv("sprDir") == "Dọc")
			{
				x3 = "Doc";
			}
			else
			{
				x3 = ((Fv("sprDir") == "Chọn 2 điểm") ? "Chon" : "Ngang");
			}
			string text3 = FireInit() + "(rb:defaults)(np:defaults)(setq *rb:mode* \"SPK\" *rb:spk* \"" + text + "\"" + PubLisp() + ")(rb:regw \"SpkType\" *rb:spk*)(setq *rb:blkname* (rb:spkname *rb:spk*) *rb:blk* (rb:findblk *rb:blkname*) *rb:combo* " + (combo ? "T" : "nil") + " *rb:pstep* " + Lq(x) + " *rb:z* " + Lq(x2) + " *rb:un* " + Lq(Fv("sprUnit")) + " *rb:d* " + Lq(x3) + " *rb:mxs* " + Lq(Fv("sprMx")) + " *rb:mx* (rb:num *rb:mxs*) *rb:stps* " + Lq(Fv("sprStep")) + " *rb:stp* (rb:num *rb:stps*) *rb:del* \"" + (Fb("sprDelete") ? "1" : "0") + "\")";
			if (combo)
			{
				string text4 = text3;
				text3 = text4 + "(setq *np:main* nil *np:dir* " + Lq((Fv("pipeDir") == "Ngang") ? "Ngang" : ((Fv("pipeDir") == "Dọc") ? "Doc" : "Auto")) + " *np:mainp* \"" + (Fb("pipeMain") ? "1" : "0") + "\" *np:skip25* \"" + (Fb("pipeSkip") ? "1" : "0") + "\" *np:blkmode* \"" + (Fb("pipeBlock") ? "1" : "0") + "\" *np:clu* \"" + (Fb("pipeCluster") ? "1" : "0") + "\")";
			}
			bool autoZone = !pubMode && RegGet("XKAuto") == "1";
			string wallSpec = autoZone ? "(\"XuongWall|KhoWall\" \"LANY\" \"Layer TUONG XUONG hoac TUONG KHO\")" : "(\"Wall|RoomWall\" \"LANY\" \"Layer TUONG BAO hoac TUONG PHONG\")";
			string text5 = "((\"" + text2 + "\" \"B\" \"Block DAU PHUN " + (flag ? "HUONG LEN" : "HUONG XUONG") + "\") " + wallSpec + (combo ? " (\"Main\" \"LM\" \"Layer ONG CHINH\")" : "") + ")";
			text3 = text3 + "(setq *pcui:errs* (rb:chkall '" + text5 + ")) (if *pcui:errs* (progn (princ \"\\nKhai bao chua du de chay PCCC:\") (foreach *pcui:e* *pcui:errs* (princ (strcat \"\\n - \" *pcui:e*))) (princ)) (rb:run))(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))(princ))";
			Send(text3);
		}
	}

	// Tự động: khoảng cách và loại khu vực lấy theo layer tường, khóa 2 ô chọn chung
	private static void SetSprAutoState(System.Windows.Controls.TextBox mx, System.Windows.Controls.ComboBox zone)
	{
		bool manual = pubMode || RegGet("XKAuto") != "1";
		if (mx != null)
		{
			mx.IsEnabled = manual;
		}
		if (zone != null)
		{
			zone.IsEnabled = manual;
		}
	}

	private static string SprMxDef(string z)
	{
		if (!(z == "Kho"))
		{
			return "4";
		}
		return "3";
	}

	private static void SprinklerBuild(StackPanel p, bool combo)
	{
		string pfx = PKey("sprMx_") ?? "UI_spk_sprMx_";
		System.Windows.Controls.ComboBox zoneCb = null;
		System.Windows.Controls.ComboBox pstepCb = null;
		System.Windows.Controls.TextBox mxTb = null;
		bool loading = false;
		Func<string> zoneOf = () =>
		{
			string result = ((!pubMode) ? ((zoneCb == null || !(Convert.ToString(zoneCb.SelectedItem) == "Kho")) ? "Xuong" : "Kho") : "Congcong");
			return result;
		};
		Action loadMx = () =>
		{
			if (mxTb != null)
			{
				string text = zoneOf();
				string text2 = RegGet(pfx + text);
				loading = true;
				mxTb.Text = ((text2.Length > 0) ? text2 : SprMxDef(text));
				loading = false;
			}
		};
		BuildingBar(p, () =>
		{
			if (pstepCb != null)
			{
				pstepCb.IsEnabled = pubMode;
				RowOf(pstepCb).Visibility = (pubMode ? Visibility.Visible : Visibility.Collapsed);
			}
			if (zoneCb != null)
			{
				loading = true;
				zoneCb.ItemsSource = (pubMode ? new string[1] { "Công cộng" } : new string[1] { bldKho ? "Kho" : "Xưởng" });
				zoneCb.SelectedIndex = 0;
				RowOf(zoneCb).Visibility = (pubMode ? Visibility.Collapsed : Visibility.Visible);
				loading = false;
				loadMx();
			}
			SetSprAutoState(mxTb, zoneCb);
		});
		FireFieldGroup(p, "1  LOẠI ĐẦU PHUN, KHU VỰC VÀ HƯỚNG BỐ TRÍ", (StackPanel g) =>
		{
			FireChoice(g, "sprType", "Loại đầu phun (block đã khai báo)", new string[2] { "Hướng lên", "Hướng xuống" }, (RegGet("SpkType") == "DN") ? 1 : 0);
			FireChoice(g, "sprZone", "Loại khu vực", pubMode ? new string[1] { "Công cộng" } : new string[1] { bldKho ? "Kho" : "Xưởng" }, 0);
			FireChoice(g, "sprDir", "Phương rải", new string[3] { "Ngang", "Dọc", "Chọn 2 điểm" }, 0);
			FireChoice(g, "sprPStep", "Nhà công cộng · bước rải", new string[3] { "1. Rải đầu phun hành lang", "2. Rải đầu phun trong các phòng", "Cả hai bước (1 + 2)" }, 0);
			pstepCb = fireFields["sprPStep"] as System.Windows.Controls.ComboBox;
			pstepCb.IsEnabled = pubMode;
			RowOf(pstepCb).Visibility = (pubMode ? Visibility.Visible : Visibility.Collapsed);
			FireChoice(g, "sprUnit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireText(g, "sprMx", "Khoảng cách tối đa (m)", "4");
			FireText(g, "sprStep", "Bội số làm tròn (mm)", "50");
			FireToggle(g, "sprDelete", "Xóa block mẫu sau khi rải", value: false);
			zoneCb = fireFields["sprZone"] as System.Windows.Controls.ComboBox;
			RowOf(zoneCb).Visibility = (pubMode ? Visibility.Collapsed : Visibility.Visible);
			mxTb = fireFields["sprMx"] as System.Windows.Controls.TextBox;
			loadMx();
			SetSprAutoState(mxTb, zoneCb);
			mxTb.TextChanged += (object s, TextChangedEventArgs e) =>
			{
				if (!loading)
				{
					RegSet(pfx + zoneOf(), mxTb.Text.Trim());
				}
			};
			zoneCb.SelectionChanged += (object s, SelectionChangedEventArgs e) =>
			{
				if (!loading && zoneCb.SelectedItem != null)
				{
					loadMx();
				}
			};
		});
		if (combo)
		{
			FireFieldGroup(p, "2  THÔNG SỐ NỐI ỐNG", (StackPanel g) =>
			{
				FireChoice(g, "pipeDir", "Hướng nhánh", new string[3] { "Tự động", "Ngang", "Dọc" }, 0);
				FireToggle(g, "pipeMain", "Vẽ thêm ống chính theo DN", value: true);
				FireToggle(g, "pipeSkip", "Bỏ qua ống DN25 (dùng DN32)", value: true);
				FireToggle(g, "pipeBlock", "Nhánh đầu → block → rải các nhánh còn lại", value: true);
				FireToggle(g, "pipeCluster", "Nối tất cả đầu phun thành 1 cụm rồi mới vẽ ống chính", value: false);
				g.Children.Add(T("Chỉ hỏi chọn đầu cấp nước khi bật “Vẽ thêm ống chính theo DN”.", 10.0, muted, bold: false));
			});
		}
	}

	private static void ShowSprinklerSettings(bool combo)
	{
		paramScope = "spk";
		SpecialSettingsPage(combo ? "RẢI ĐẦU PHUN + NỐI ỐNG" : "RẢI ĐẦU PHUN", "rb", (StackPanel p) =>
		{
			SprinklerBuild(p, combo);
		}, () =>
		{
			SprinklerSubmit(combo);
		}, combo ? new Action(ShowSprAuto) : new Action(ShowSprStep), "‹  QUAY LẠI");
	}

	private static void PipeSubmit()
	{
		if (EnsurePcPath())
		{
			string x;
			if (Fv("pipeDir") == "Ngang")
			{
				x = "Ngang";
			}
			else
			{
				x = ((Fv("pipeDir") == "Dọc") ? "Doc" : "Auto");
			}
			string code = FireInit() + "(np:defaults)(setq" + PubLisp() + " *np:dir* " + Lq(x) + " *np:mainp* \"" + (Fb("pipeMain") ? "1" : "0") + "\" *np:skip25* \"" + (Fb("pipeSkip") ? "1" : "0") + "\" *np:blkmode* \"" + (Fb("pipeBlock") ? "1" : "0") + "\" *np:clu* \"" + (Fb("pipeCluster") ? "1" : "0") + "\") (if (or (null *np:hd*) (< (length *np:hd*) 2)) (princ \"\\nHay chon it nhat 2 block dau phun truoc.\") (if (not (np:mainsok)) (princ \"\\nHay chon ong chinh hoac khai bao layer ONG CHINH.\") (np:run)))(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))(princ))";
			Send(code);
		}
	}

	private static void PipesBuild(StackPanel p)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "1  ĐỐI TƯỢNG TRÊN BẢN VẼ", (StackPanel g) =>
		{
			if (pubMode)
			{
				System.Windows.Controls.Button chainBtn = Action("NỐI TỪNG ĐẦU PHUN (chọn lần lượt → chọn ống)");
				chainBtn.Click += (object s, RoutedEventArgs e) =>
				{
					if (EnsurePcPath())
					{
						Send(FireInit() + "(np:defaults)(setq *np:skip25* \"" + (Fb("pipeSkip") ? "1" : "0") + "\")(np:chain)(princ))");
					}
				};
				g.Children.Add(chainBtn);
				g.Children.Add(T("Chọn đầu phun thứ 1, 2, 3... rồi chọn 1 ống: tự vẽ ống nối các đầu phun theo thứ tự và nối vào ống đã chọn. Enter để kết thúc.", 10.0, muted, bold: false));
			}
			System.Windows.Controls.Button button = Action("CHỌN CÁC ĐẦU PHUN");
			button.Click += (object s, RoutedEventArgs e) =>
			{
				if (EnsurePcPath())
				{
					Send(FireInit() + "(np:defaults)(setq *np:hd* (np:pickhd) *np:main* nil)(princ))");
				}
			};
			g.Children.Add(button);
			System.Windows.Controls.Button button2 = Action("CHỌN ỐNG CHÍNH THỦ CÔNG");
			button2.Click += (object s, RoutedEventArgs e) =>
			{
				if (EnsurePcPath())
				{
					Send(FireInit() + "(np:defaults)(setq *np:main* (np:pickmain))(princ))");
				}
			};
			g.Children.Add(button2);
			System.Windows.Controls.Button button3 = Action("DÙNG LAYER ỐNG CHÍNH ĐÃ KHAI BÁO");
			button3.Click += (object s, RoutedEventArgs e) =>
			{
				if (EnsurePcPath())
				{
					Send(FireInit() + "(np:defaults)(setq *np:main* nil)(princ))");
				}
			};
			g.Children.Add(button3);
			System.Windows.Controls.Button button4 = Action("BỎ CHỌN ĐỐI TƯỢNG");
			button4.Click += (object s, RoutedEventArgs e) =>
			{
				if (EnsurePcPath())
				{
					Send(FireInit() + "(setq *np:hd* nil *np:main* nil)(princ))");
				}
			};
			g.Children.Add(button4);
		});
		FireFieldGroup(p, "2  QUY TẮC VẼ", (StackPanel g) =>
		{
			FireChoice(g, "pipeDir", "Hướng nhánh", new string[3] { "Tự động", "Ngang", "Dọc" }, 0);
			FireToggle(g, "pipeMain", "Vẽ thêm ống chính", value: true);
			FireToggle(g, "pipeSkip", "Bỏ qua nhánh DN25", value: true);
			FireToggle(g, "pipeBlock", "Gom nhánh thành block", value: true);
			FireToggle(g, "pipeCluster", "Vẽ theo cụm", value: false);
		});
	}

	private static void ShowPipes()
	{
		paramScope = "spk";
		SpecialSettingsPage("NỐI ỐNG ĐẦU PHUN", null, PipesBuild, PipeSubmit, ShowSprStep, "‹  QUAY LẠI");
	}

	private static void RoomSubmit()
	{
		double num = FireNum("off");
		double num2 = FireNum("sag");
		if (double.IsNaN(num) || num < 0.0)
		{
			System.Windows.MessageBox.Show("Khoảng cách từ tường phải là số không âm.", "PC Báo cháy");
		}
		else if (double.IsNaN(num2) || Math.Abs(num2) > 1.0)
		{
			System.Windows.MessageBox.Show("Hệ số độ võng phải từ -1 đến 1 (0 = đường thẳng).", "PC Báo cháy");
		}
		else if (EnsurePcPath())
		{
			Send(FireInit() + "(rl:defaults)(setq *rb:un* " + Lq(Fv("unit")) + " *rl:off* " + Lq(Fv("off")) + " *rl:sag* " + Lq(Fv("sag")) + " *rl:rot* \"" + (Fb("rot") ? "1" : "0") + "\" *rl:wire* \"" + (Fb("wire") ? "1" : "0") + "\" *rl:del* \"" + (Fb("delete") ? "1" : "0") + "\" *rb:mode* \"ROOM\")(setq *pcui:e* (rl:valid))(if *pcui:e* (princ (strcat \"\\n\" *pcui:e*)) (rl:exec))(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))(princ))");
		}
	}

	private static void RoomBuild(StackPanel p)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "1  ĐƠN VỊ VÀ VỊ TRÍ", (StackPanel g) =>
		{
			FireChoice(g, "unit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireText(g, "off", "Cách tường phòng (mm)", "0");
			FireToggle(g, "rot", "Xoay đèn theo hướng cửa", value: true);
		});
		FireFieldGroup(p, "2  DÂY ARC NỐI ĐẦU BÁO", (StackPanel g) =>
		{
			FireToggle(g, "wire", "Vẽ cung nối đèn báo phòng với các đầu báo", value: true);
			FireText(g, "sag", "Độ võng cung (-1 đến 1, 0 = thẳng)", "0.2");
		});
		FireFieldGroup(p, "3  KẾT THÚC", (StackPanel g) =>
		{
			FireToggle(g, "delete", "Xóa block mẫu sau khi vẽ", value: false);
		});
	}

	private static void ShowRoomSettings()
	{
		FireSettingsPage("room", "F  ĐÈN BÁO PHÒNG + DÂY ARC", RoomBuild);
	}

	private static void ShowFireSettings(string id)
	{
		switch (id)
		{
		case "extinguisher":
			ShowExtSettings();
			break;
		case "spkswap":
			ShowSpkSwapSettings();
			break;
		case "sprinkler":
			ShowSprinklerSettings(combo: false);
			break;
		case "sprinkler_all":
			ShowSprinklerSettings(combo: true);
			break;
		case "pipes":
			ShowPipes();
			break;
		case "quick":
			ShowQuick();
			break;
		case "room":
			ShowRoomSettings();
			break;
		default:
			FireSettingsPage(id, FireTitle(id), FireBuilder(id));
			break;
		}
	}

	private static string FireTitle(string id)
	{
		return id switch
		{
			"smoke_flat" => "A  ĐẦU BÁO KHÓI · MÁI PHẲNG", 
			"smoke_slope" => "A  ĐẦU BÁO KHÓI · MÁI DỐC", 
			"heat_flat" => "B  ĐẦU BÁO NHIỆT · MÁI PHẲNG", 
			"heat_slope" => "B  ĐẦU BÁO NHIỆT · MÁI DỐC", 
			"beam" => "C  ĐẦU BÁO TIA CHIẾU (BEAM)", 
			"door" => "D  CHUÔNG · ĐÈN · NÚT ẤN", 
			_ => "E  DÂY NỐI ĐẦU BÁO", 
		};
	}

	private static Action<StackPanel> FireBuilder(string id)
	{
		if (id.StartsWith("smoke"))
		{
			bool slope = id == "smoke_slope";
			return (StackPanel p) =>
			{
				SmokeBuild(p, slope);
			};
		}
		if (id.StartsWith("heat"))
		{
			bool slope2 = id == "heat_slope";
			return (StackPanel p) =>
			{
				HeatBuild(p, slope2);
			};
		}
		if (id == "beam")
		{
			return BeamBuild;
		}
		if (id == "door")
		{
			return DoorBuild;
		}
		return WireBuild;
	}

	private static void SmokeBuild(StackPanel p, bool slope)
	{
		FireFieldGroup(p, "1  ĐƠN VỊ VÀ BỐ TRÍ", (StackPanel g) =>
		{
			FireChoice(g, "unit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireChoice(g, "direction", "Phương bố trí", new string[3] { "Ngang", "Dọc", "Chọn 2 điểm" }, 0);
			FireText(g, "mx", "Khoảng cách tối đa (m)", "10.2");
			FireText(g, "step", "Bội số làm tròn (mm)", "50");
			FireToggle(g, "delete", "Xóa block mẫu sau khi rải", value: false);
		});
		FireFieldGroup(p, "2  KHOẢNG CÁCH ĐẾN TƯỜNG / NHỌN", (StackPanel g) =>
		{
			FireText(g, "wall", "Cách tường tối đa (m)", slope ? "10.2" : "5.1");
			if (!slope)
			{
				FireText(g, "far", "Cách điểm xa nhất (m)", "7.2");
			}
			FireText(g, "rw", "Nhọn rộng từ mức này (m)", "2.5");
		});
		if (slope)
		{
			FireFieldGroup(p, "3  ĐẦU BÁO GẦN ĐỈNH MÁI", (StackPanel g) =>
			{
				FireChoice(g, "side", "Bên đặt đầu báo", new string[3] { "Tự động", "Trái / Trên", "Phải / Dưới" }, 0);
				FireText(g, "dmin", "Cách đỉnh mái từ (m)", "0.5");
				FireText(g, "dmax", "Đến (m)", "1.5");
			});
		}
	}

	private static void HeatBuild(StackPanel p, bool slope)
	{
		FireFieldGroup(p, "1  ĐƠN VỊ VÀ BỐ TRÍ", (StackPanel g) =>
		{
			FireChoice(g, "unit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireChoice(g, "direction", "Phương bố trí", new string[3] { "Ngang", "Dọc", "Chọn 2 điểm" }, 0);
			FireText(g, "mx", "Khoảng cách giữa đầu báo (m)", "7.2");
			FireText(g, "wall", "Cách tường tối đa (m)", "3.6");
			FireText(g, "far", "Khoảng cách điểm xa nhất (m)", "5.1");
			FireText(g, "step", "Bội số làm tròn (mm)", "50");
			FireToggle(g, "delete", "Xóa block mẫu sau khi rải", value: false);
		});
		FireFieldGroup(p, "2  DẦM SÂU", (StackPanel g) =>
		{
			FireToggle(g, "deep", "Có dầm sâu hơn 0,3 m", value: false);
			FireText(g, "red", "Giảm khoảng cách (%)", "30");
		});
		if (slope)
		{
			FireFieldGroup(p, "3  ĐỈNH MÁI VÀ NHỌN", (StackPanel g) =>
			{
				FireText(g, "rw", "Nhọn rộng từ mức này (m)", "2.5");
				FireChoice(g, "side", "Bên đặt đầu báo", new string[3] { "Tự động", "Trái / Trên", "Phải / Dưới" }, 0);
				FireText(g, "dmin", "Cách đỉnh từ (m)", "0.5");
				FireText(g, "dmax", "Đến (m)", "1.5");
			});
		}
	}

	private static void BeamBuild(StackPanel p)
	{
		FireFieldGroup(p, "1  QUY TẮC LẮP ĐẶT", (StackPanel g) =>
		{
			FireChoice(g, "unit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireChoice(g, "case", "Trường hợp trần", new string[2] { "1.1 · Trần ≤ 600 mm", "1.2 · Trần > 600 mm" }, 0);
			FireChoice(g, "direction", "Phương tia", new string[4] { "Tự động", "Ngang", "Dọc", "Chọn 2 điểm" }, 0);
		});
		FireFieldGroup(p, "2  KHOẢNG CÁCH VÀ GIỚI HẠN", (StackPanel g) =>
		{
			FireText(g, "mx", "Khoảng cách tia (m)", "14.4");
			FireText(g, "wall", "Cách tường (m)", "7.2");
			FireText(g, "height", "Chiều cao lắp đặt H (m)", "8");
			FireText(g, "pct", "% khoảng cách tia khi trần cao", "25");
			FireText(g, "pctw", "% cách tường khi trần cao", "12.5");
			FireText(g, "maxlen", "Chiều dài cặp beam tối đa (m)", "100");
		});
		FireFieldGroup(p, "3  NHỌN VÀ KHE HỞ", (StackPanel g) =>
		{
			FireText(g, "ridge", "Nhọn rộng từ (m)", "2.5");
			FireText(g, "gap", "Khe hở giữa vùng (mm)", "300");
			FireText(g, "offset", "Cách tường bổ sung (mm)", "0");
			FireToggle(g, "delete", "Xóa block mẫu sau khi bố trí", value: false);
		});
	}

	private static void DoorBuild(StackPanel p)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "1  BỐ TRÍ CỤM TẠI CỬA", (StackPanel g) =>
		{
			FireChoice(g, "unit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireChoice(g, "corner", "Góc bắt đầu", new string[5] { "Tự động", "Dưới phải", "Dưới trái", "Trên phải", "Trên trái" }, 0);
			FireText(g, "cols", "Số cột block", "2");
			FireText(g, "offset", "Khoảng lùi khỏi góc cửa", "0");
			FireText(g, "gap", "Khe giữa các block", "0");
			FireToggle(g, "skip", "Bỏ qua cửa có block mẫu gần đó", value: true);
			FireToggle(g, "rotate", "Xoay theo phương cửa / tường", value: true);
		});
		FireFieldGroup(p, "2  BỔ SUNG BLOCK DỌC TƯỜNG", (StackPanel g) =>
		{
			FireToggle(g, "supplement", "Bổ sung thiết bị dọc tường", value: true);
			FireText(g, "maxspace", "Khoảng cách tối đa dọc tường", "30");
			FireText(g, "walloffset", "Cách tường bổ sung", "0");
		});
		FireFieldGroup(p, "3  KẾT THÚC", (StackPanel g) =>
		{
			FireToggle(g, "delete", "Xóa block mẫu sau khi chạy", value: false);
		});
	}

	private static void WireBuild(StackPanel p)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "1  CHỌN ĐẦU BÁO", (StackPanel g) =>
		{
			FireChoice(g, "detectmode", "Nguồn đầu báo", new string[2] { "Tự nhận diện", "Chọn trên bản vẽ" }, 0);
			FireChoice(g, "unit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireToggle(g, "labels", "Ghi nhãn vòng dây", value: true);
		});
		FireFieldGroup(p, "2  GIỚI HẠN MỖI VÒNG", (StackPanel g) =>
		{
			FireText(g, "area", "Diện tích tối đa (m²)", "2000");
			FireText(g, "count", "Số đầu báo tối đa", "40");
			FireText(g, "tolerance", "Dung sai gom hàng (%)", "35");
		});
		FireFieldGroup(p, "3  KIỂU ĐI DÂY", (StackPanel g) =>
		{
			FireChoice(g, "turn", "Phía vòng chữ U", new string[2] { "Trái", "Phải" }, 0);
			FireChoice(g, "order", "Thứ tự hàng", new string[2] { "Từ trên xuống", "Từ dưới lên" }, 0);
			FireText(g, "radius", "Bán kính bo góc (bản vẽ)", "0");
		});
		FireFieldGroup(p, "4  HỘP KỸ THUẬT / CUỐI KÊNH", (StackPanel g) =>
		{
			FireToggle(g, "tech", "Bố trí hộp kỹ thuật và ghi chú", value: true);
			FireChoice(g, "techside", "Cạnh tường đặt hộp", new string[4] { "Dưới", "Trên", "Trái", "Phải" }, 0);
			FireText(g, "ext", "Chiều dài dây kéo dài (m)", "5");
			FireToggle(g, "eol", "Đặt điện trở cuối kênh", value: true);
		});
	}

	private static void ExitSubmit(string what)
	{
		string[] array = new string[9] { "exSp", "exFar", "exEoff", "exMoff", "exMinw", "exCabd", "exMina", "exTol", "exWmax" };
		foreach (string text in array)
		{
			if (fireFields.ContainsKey(text))
			{
				double num = FireNum(text);
				if (double.IsNaN(num) || num < 0.0)
				{
					System.Windows.MessageBox.Show("Giá trị \"" + text + "\" phải là số không âm.", "PCEX");
					return;
				}
			}
		}
		if ((fireFields.ContainsKey("exSp") && FireNum("exSp") <= 0.0) || (fireFields.ContainsKey("exFar") && FireNum("exFar") <= 0.0) || (fireFields.ContainsKey("exWmax") && FireNum("exWmax") <= 0.0))
		{
			System.Windows.MessageBox.Show("Khoảng cách exit, khoảng xa cửa và bề rộng đường thoát nạn phải lớn hơn 0.", "PCEX");
		}
		else if (EnsurePcPath())
		{
			string text2 = FireInit() + "(ex:defaults)(setq" + PubLisp() + " *ex:what* " + Lq(what) + " *rb:un* " + Lq(Fv("exUnit")) + ExStr("*ex:sp*", "exSp") + ExStr("*ex:far*", "exFar") + ExStr("*ex:eoff*", "exEoff") + ExStr("*ex:moff*", "exMoff") + ExStr("*ex:minw*", "exMinw") + ExStr("*ex:cabd*", "exCabd") + ExStr("*ex:mina*", "exMina") + ExStr("*ex:tol*", "exTol") + ExStr("*ex:wmax*", "exWmax") + ExStr("*ex:fname*", "exFname") + ExFlag("*ex:skip*", "exSkip") + ExFlag("*ex:rot*", "exRot") + ExFlag("*ex:wire*", "exWire") + ExFlag("*ex:del*", "exDel") + ExFlag("*ex:jn*", "exJn") + ExFlag("*ex:bm*", "exBm") + ExFlag("*ex:arrleft*", "exArrLeft") + ")";
			Send(text2 + "(ex:run " + Lq(what) + ")(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))(princ))");
		}
	}

	private static void ExitBuild(StackPanel p, string what)
	{
		BuildingBar(p, null);
		FireFieldGroup(p, "1  ĐƠN VỊ VÀ KHU VỰC", (StackPanel g) =>
		{
			FireChoice(g, "exUnit", "Đơn vị bản vẽ", new string[3] { "mm", "cm", "m" }, 0);
			FireText(g, "exMina", "Bỏ qua khu vực nhỏ hơn (m²)", "2");
		});
		if (what != "EMG")
		{
			FireFieldGroup(p, "2  ĐÈN EXIT", (StackPanel g) =>
			{
				FireText(g, "exSp", "Khoảng cách tối đa giữa các đèn exit (m)", "25");
				FireText(g, "exFar", "Xa cửa thoát nạn hơn (m) → dùng exit 2 mũi tên", "50");
				FireText(g, "exEoff", "Đèn exit lùi khỏi mép cửa (mm)", "200");
				FireText(g, "exMinw", "Cửa hẹp hơn thì bỏ qua (mm)", "700");
				FireToggle(g, "exRot", "Đèn exit xoay theo cửa (cửa đứng xoay 90°)", value: true);
			});
		}
		if (what != "EMG")
		{
			FireFieldGroup(p, "3  NHÀ XƯỞNG, KHO (F5)", (StackPanel g) =>
			{
				FireText(g, "exTol", "Chênh lệch (%) giữa 2 hướng → exit 2 mũi tên", "30");
				FireText(g, "exWmax", "Bề rộng đường thoát nạn tối đa (m), nhận giao cắt", "4");
				FireToggle(g, "exJn", "Ưu tiên exit mũi tên tại giao cắt / ngã ba", value: true);
				FireToggle(g, "exBm", "Đặt exit tại giao cắt với dầm (layer DẦM)", value: true);
			});
		}
		if (what != "EXIT")
		{
			FireFieldGroup(p, "4  ĐÈN SỰ CỐ", (StackPanel g) =>
			{
				FireText(g, "exMoff", "Khe hở đèn sự cố - block kế bên (mm, 0 = sát)", "0");
				FireText(g, "exCabd", "Tủ vách tường - nút ấn gần hơn (m): chỉ 1 đèn sự cố", "10");
			});
		}
		if (what != "EMG")
		{
			FireFieldGroup(p, "5  BLOCK MŨI TÊN (dynamic)", (StackPanel g) =>
			{
				FireToggle(g, "exArrLeft", "Block mũi tên mẫu chỉ về -X (mặc định +X)", value: false);
				FireText(g, "exFname", "Tên thông số LẬT của block mũi tên (trống = tự nhận)", "");
				System.Windows.Controls.Button button = Action("XEM THÔNG SỐ LẬT (PCEXFLIP)");
				button.Click += (object s, RoutedEventArgs e) =>
				{
					RunNative("PCEXFLIP");
				};
				g.Children.Add(button);
			});
		}
		FireFieldGroup(p, "6  KẾT THÚC", (StackPanel g) =>
		{
			FireToggle(g, "exSkip", "Bỏ qua vị trí đã có đèn", value: true);
			FireToggle(g, "exWire", "Vẽ dây nối các đèn cùng khu vực (layer dây exit / sự cố)", value: false);
			FireToggle(g, "exDel", "Xóa block mẫu sau khi vẽ", value: false);
		});
		FireFieldGroup(p, "7  TIỆN ÍCH", (StackPanel g) =>
		{
			System.Windows.Controls.Button setup = Action("KHAI BÁO LAYER / BLOCK");
			setup.Click += (object s, RoutedEventArgs e) => { RunNative("PCLSETUP"); };
			g.Children.Add(setup);
			System.Windows.Controls.Button status = Action("KIỂM TRA TRẠNG THÁI PCEX");
			status.Click += (object s, RoutedEventArgs e) =>
			{
				if (EnsurePcPath()) Send(FireInit() + "(pcex:status)(princ))");
			};
			g.Children.Add(status);
		});
	}

	private static void ShowExitSettings(string what)
	{
		string title;
		if (what == "EXIT")
		{
			title = "ĐÈN EXIT";
		}
		else
		{
			title = ((what == "EMG") ? "ĐÈN SỰ CỐ" : "ĐÈN EXIT + ĐÈN SỰ CỐ");
		}
		paramScope = "exit";
		SpecialSettingsPage(title, "rb", (StackPanel p) =>
		{
			ExitBuild(p, what);
		}, () =>
		{
			ExitSubmit(what);
		}, () =>
		{
			ShowExit();
		}, "‹  QUAY LẠI ĐÈN EXIT / SỰ CỐ");
	}

	private static string SecTitle(string sec)
	{
		return sec switch
		{
			"PCEX" => "C  ĐÈN EXIT / SỰ CỐ · PCEX", 
			"PCBC" => "B  HỆ THỐNG BÁO CHÁY · PCBC", 
			"PCCC" => "A  HỆ THỐNG CHỮA CHÁY · PCCC", 
			"PCXS" => "E  MẶT CẮT NHÀ XƯỞNG / KHO · PCXSEC", 
			_ => "D  DIM KHOẢNG CÁCH · PCDIM", 
		};
	}

	private static string[] SectionDecl(string sec)
	{
		return sec switch
		{
			"PCCC" => new string[10] { "Wall", "XuongWall", "KhoWall", "RoomWall", "Main", "BlkUp", "BlkDn", "CabS", "CabD", "ExtBlk" }, 
			"PCBC" => new string[25]
			{
				"Wall", "HallWall", "Ridge", "Beam", "Apex", "Door", "Col", "RoomDoor", "RoomWall", "WLay",
				"DBlk", "HBlk", "BmBlk", "DrBlks", "DrSup", "DrOut", "PbBlks", "RoomLamp", "TechBlk", "EolBlk",
				"NoteBlk", "BmProp", "NoteM2", "NoteZn", "NoteUnit"
			}, 
			"PCEX" => new string[13]
			{
				"Wall", "RoomWall", "Door", "ExitPath", "Beam", "ExWire", "EmWire", "ExBlk", "ExArr", "Ex2Arr",
				"EmBlk", "CabS", "CabD"
			}, 
			"PCXS" => new string[3] { "Wall", "Apex", "Main" }, 
			_ => new string[5] { "Wall", "Beam", "Apex", "DimAuto", "DimBtn" }, 
		};
	}

	private static void PipeSelHeads()
	{
		if (EnsurePcPath())
		{
			Send(FireInit() + "(np:defaults)(setq *np:hd* (np:pickhd) *np:main* nil)(princ))");
		}
	}

	private static void PipeSelMains()
	{
		if (EnsurePcPath())
		{
			Send(FireInit() + "(np:defaults)(setq *np:main* (np:pickmain))(princ))");
		}
	}

	private static Block MkBlock(string title, string scope, Action<StackPanel> build, string[] labels, Action[] runs)
	{
		Block block = new Block();
		block.Title = title;
		block.Scope = scope;
		block.Build = build;
		block.Labels = labels;
		block.Runs = runs;
		return block;
	}

	private static List<Block> SectionBlocks(string sec)
	{
		List<Block> list = new List<Block>();
		switch (sec)
		{
		case "PCCC":
			list.Add(MkBlock("1  RẢI ĐẦU PHUN · NỐI ỐNG", "spk", (StackPanel p) =>
			{
				SprinklerBuild(p, combo: true);
			}, new string[5] { "RẢI ĐẦU PHUN", "RẢI + NỐI ỐNG", "CHỌN ĐẦU PHUN", "CHỌN ỐNG CHÍNH", "NỐI ỐNG CÓ SẴN" }, new Action[5]
			{
				() =>
				{
					SprinklerSubmit(combo: false);
				},
				() =>
				{
					SprinklerSubmit(combo: true);
				},
				PipeSelHeads,
				PipeSelMains,
				PipeSubmit
			}));
			list.Add(MkBlock("2  BÌNH CHỮA CHÁY", "ext", ExtBuild, new string[1] { "VẼ BÌNH CHỮA CHÁY" }, new Action[1] { ExtSubmit }));
			break;
		case "PCBC":
			list.Add(MkBlock("1  VẼ NHANH LIÊN TIẾP", "quick", QuickBuild, new string[1] { "CHẠY VẼ NHANH" }, new Action[1] { QuickSubmit }));
			list.Add(MkBlock("2  ĐẦU BÁO KHÓI · MÁI PHẲNG", "smoke_flat", (StackPanel p) =>
			{
				SmokeBuild(p, slope: false);
			}, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("smoke_flat");
				}
			}));
			list.Add(MkBlock("3  ĐẦU BÁO KHÓI · MÁI DỐC", "smoke_slope", (StackPanel p) =>
			{
				SmokeBuild(p, slope: true);
			}, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("smoke_slope");
				}
			}));
			list.Add(MkBlock("4  ĐẦU BÁO NHIỆT · MÁI PHẲNG", "heat_flat", (StackPanel p) =>
			{
				HeatBuild(p, slope: false);
			}, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("heat_flat");
				}
			}));
			list.Add(MkBlock("5  ĐẦU BÁO NHIỆT · MÁI DỐC", "heat_slope", (StackPanel p) =>
			{
				HeatBuild(p, slope: true);
			}, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("heat_slope");
				}
			}));
			list.Add(MkBlock("6  ĐẦU BÁO TIA CHIẾU (BEAM)", "beam", BeamBuild, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("beam");
				}
			}));
			list.Add(MkBlock("7  CHUÔNG · ĐÈN · NÚT ẤN", "door", DoorBuild, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("door");
				}
			}));
			list.Add(MkBlock("8  DÂY NỐI ĐẦU BÁO", "wire", WireBuild, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("wire");
				}
			}));
			list.Add(MkBlock("9  ĐÈN BÁO PHÒNG + DÂY ARC", "room", RoomBuild, new string[1] { "CHẠY" }, new Action[1]
			{
				() =>
				{
					FireSubmit("room");
				}
			}));
			break;
		case "PCXS":
			list.Add(MkBlock("1  VẼ NHANH MẶT CẮT", "xsec", SectionBuild, new string[1] { "VẼ MẶT CẮT" }, new Action[1] { () => TrackedRun(SectionSubmit) }));
			list.Add(MkBlock("2  DIM NHANH MẶT CẮT", "xsecdim", SectionDimBuild, new string[2] { "CHẠY DIM", "XÓA DIM" }, new Action[2] { SectionDimSubmit, SectionDimClear }));
			list.Add(MkBlock("3  GIAN PHÒNG CÓ TRẦN (BỔ SUNG VÀO MẶT CẮT)", "xsecroom", SectionRoomBuild, new string[1] { "VẼ GIAN PHÒNG" }, new Action[1] { () => TrackedRun(SectionRoomSubmit) }));
			break;
		case "PCEX":
			list.Add(MkBlock("1  ĐÈN EXIT · ĐÈN SỰ CỐ", "exit", (StackPanel p) =>
			{
				ExitBuild(p, "BOTH");
			}, new string[3] { "VẼ ĐÈN EXIT", "VẼ ĐÈN SỰ CỐ", "VẼ EXIT + SỰ CỐ" }, new Action[3]
			{
				() =>
				{
					ExitSubmit("EXIT");
				},
				() =>
				{
					ExitSubmit("EMG");
				},
				() =>
				{
					ExitSubmit("BOTH");
				}
			}));
			break;
		}
		return list;
	}

	private static void TableGroup(StackPanel content, string title, Action<StackPanel> fill)
	{
		TextBlock textBlock = T(title, 11.0, teal, bold: true);
		textBlock.Margin = new Thickness(2.0, 8.0, 2.0, 3.0);
		content.Children.Add(textBlock);
		StackPanel stackPanel = new StackPanel();
		fill(stackPanel);
		content.Children.Add(new Border
		{
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0, 1.0, 1.0, 0.0),
			Child = stackPanel
		});
	}

	private static UIElement BlockView(Block b, List<Action<bool>> sink)
	{
		paramScope = b.Scope;
		tableMode = true;
		ResetFields();
		Dictionary<string, System.Windows.Controls.Control> fields = fireFields;
		StackPanel stackPanel = new StackPanel();
		try
		{
			b.Build(stackPanel);
		}
		finally
		{
			tableMode = false;
			paramScope = null;
		}
		StackPanel stackPanel2 = new StackPanel();
		stackPanel2.Margin = new Thickness(0.0, 0.0, 0.0, 9.0);
		StackPanel stackPanel3 = stackPanel2;
		System.Windows.Controls.Button head = new System.Windows.Controls.Button
		{
			Content = "▼  " + b.Title,
			Background = panel,
			Foreground = teal,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0),
			FontWeight = FontWeights.SemiBold,
			FontSize = 12.0,
			Padding = new Thickness(10.0, 6.0, 10.0, 6.0),
			HorizontalContentAlignment = System.Windows.HorizontalAlignment.Left,
			Cursor = System.Windows.Input.Cursors.Hand
		};
		StackPanel inner = new StackPanel
		{
			Margin = new Thickness(0.0, 6.0, 0.0, 0.0)
		};
		WrapPanel wrapPanel = new WrapPanel();
		for (int i = 0; i < b.Labels.Length; i++)
		{
			Action run = b.Runs[i];
			System.Windows.Controls.Button button = Action(b.Labels[i]);
			button.Padding = new Thickness(12.0, 6.0, 12.0, 6.0);
			button.Margin = new Thickness(0.0, 0.0, 6.0, 6.0);
			button.Click += (object x, RoutedEventArgs y) =>
			{
				fireFields = fields;
				firePageId = b.Scope;
				run();
			};
			wrapPanel.Children.Add(button);
		}
		inner.Children.Add(wrapPanel);
		inner.Children.Add(stackPanel);
		Action<bool> setOpen = (bool open) =>
		{
			inner.Visibility = ((!open) ? Visibility.Collapsed : Visibility.Visible);
			head.Content = (open ? "▼  " : "▶  ") + b.Title;
		};
		head.Click += (object x, RoutedEventArgs y) =>
		{
			setOpen(inner.Visibility != Visibility.Visible);
		};
		sink.Add(setOpen);
		stackPanel3.Children.Add(head);
		stackPanel3.Children.Add(inner);
		return stackPanel3;
	}

	private static void DimChk(StackPanel t, string id, string title)
	{
		string k = "UI_dim_chk_" + id;
		System.Windows.Controls.CheckBox checkBox = new System.Windows.Controls.CheckBox();
		checkBox.IsChecked = DimOn(id);
		checkBox.HorizontalAlignment = System.Windows.HorizontalAlignment.Left;
		System.Windows.Controls.CheckBox checkBox2 = checkBox;
		checkBox2.Checked += (object x, RoutedEventArgs y) =>
		{
			RegSet(k, "1");
		};
		checkBox2.Unchecked += (object x, RoutedEventArgs y) =>
		{
			RegSet(k, "0");
		};
		t.Children.Add(TableRow(title, checkBox2));
	}

	private static void DimTxt(StackPanel t, string label, string k, string def)
	{
		string text = RegGet(k);
		System.Windows.Controls.TextBox tb = new System.Windows.Controls.TextBox
		{
			Text = ((text.Length > 0) ? text : def),
			Padding = new Thickness(4.0),
			Background = panel,
			Foreground = System.Windows.Media.Brushes.White
		};
		tb.TextChanged += (object x, TextChangedEventArgs y) =>
		{
			RegSet(k, tb.Text.Trim());
		};
		t.Children.Add(TableRow(label, tb));
	}

	private static void DimCombo(StackPanel t, string label, string k, string[] opts, string def)
	{
		int num = Array.IndexOf(opts, RegOr(k, def));
		System.Windows.Controls.ComboBox cb = new System.Windows.Controls.ComboBox
		{
			ItemsSource = opts,
			SelectedIndex = ((num >= 0) ? num : 0)
		};
		cb.SelectionChanged += (object x, SelectionChangedEventArgs y) =>
		{
			if (cb.SelectedItem != null)
			{
				RegSet(k, cb.SelectedItem.ToString());
			}
		};
		t.Children.Add(TableRow(label, cb));
	}

	private static void DimTable(StackPanel p)
	{
		StackPanel stackPanel = new StackPanel();
		TextBlock textBlock = T("BẢNG THÔNG SỐ DIM", 13.0, teal, bold: true);
		textBlock.HorizontalAlignment = System.Windows.HorizontalAlignment.Center;
		stackPanel.Children.Add(textBlock);
		stackPanel.Children.Add(new Border
		{
			Height = 2.0,
			Background = red,
			Margin = new Thickness(0.0, 2.0, 0.0, 6.0)
		});
		WrapPanel wrapPanel = new WrapPanel();
		System.Windows.Controls.Button button = Action("CHẠY DIM ĐÃ CHỌN");
		button.Padding = new Thickness(12.0, 6.0, 12.0, 6.0);
		button.Margin = new Thickness(0.0, 0.0, 6.0, 6.0);
		button.Click += (object x, RoutedEventArgs y) =>
		{
			DimRun();
		};
		System.Windows.Controls.Button button2 = FlatBtn("XÓA DIM LẦN VỪA CHẠY", warn);
		button2.Click += (object x, RoutedEventArgs y) =>
		{
			DimUndo_Click(null, null);
		};
		wrapPanel.Children.Add(button);
		wrapPanel.Children.Add(button2);
		stackPanel.Children.Add(wrapPanel);
		TableGroup(stackPanel, "NHÓM DIM CẦN CHẠY · A  HỆ THỐNG CHỮA CHÁY", (StackPanel t) =>
		{
			DimChk(t, "spk", "Khoảng cách giữa các đầu phun");
			DimChk(t, "spkw", "Từ đầu phun đến tường");
			DimChk(t, "spkbm", "Nhánh đầu phun đến dầm");
		});
		TableGroup(stackPanel, "NHÓM DIM CẦN CHẠY · B  HỆ THỐNG BÁO CHÁY", (StackPanel t) =>
		{
			DimChk(t, "smoke", "Đầu báo khói");
			DimChk(t, "heat", "Đầu báo nhiệt");
			DimChk(t, "beam", "Đầu báo tia chiếu (beam)");
			DimChk(t, "apx", "Đầu báo đến đỉnh mái");
			DimChk(t, "smbm", "Đầu báo khói đến dầm");
			DimChk(t, "btn", "Nút ấn báo cháy");
		});
		TableGroup(stackPanel, "NHÓM DIM CẦN CHẠY · C  ĐÈN EXIT, ĐÈN SỰ CỐ", (StackPanel t) =>
		{
			DimChk(t, "exit", "Đèn exit");
			DimChk(t, "emg", "Đèn sự cố");
		});
		TableGroup(stackPanel, "THIẾT LẬP CHUNG", (StackPanel t) =>
		{
			DimTxt(t, "Tỷ lệ bản vẽ 1 :", "UI_dim_scale", DimScaleText());
			DimCombo(t, "Đơn vị", "UI_dim_unit", new string[3] { "mm", "cm", "m" }, "mm");
			DimTxt(t, "Cách tường (mm)", "UI_dim_off", "600");
			DimCombo(t, "Vị trí dim so với tường", "UI_dim_pos", new string[3] { "Mặc định", "Ngoài tường", "Trong tường" }, "Mặc định");
			System.Windows.Controls.CheckBox checkBox = new System.Windows.Controls.CheckBox
			{
				IsChecked = (RegOr("UI_dim_all", "1") == "1"),
				HorizontalAlignment = System.Windows.HorizontalAlignment.Left
			};
			checkBox.Checked += (object x, RoutedEventArgs y) =>
			{
				RegSet("UI_dim_all", "1");
			};
			checkBox.Unchecked += (object x, RoutedEventArgs y) =>
			{
				RegSet("UI_dim_all", "0");
			};
			t.Children.Add(TableRow("Dim mọi hàng/cột đầu phun", checkBox));
		});
		p.Children.Add(new Border
		{
			Background = panel,
			BorderBrush = lineBr,
			BorderThickness = new Thickness(1.0),
			CornerRadius = new CornerRadius(4.0),
			Padding = new Thickness(12.0, 8.0, 12.0, 10.0),
			Margin = new Thickness(0.0, 0.0, 0.0, 9.0),
			Child = stackPanel
		});
	}

	private static void ShowSectionTable(string sec)
	{
		ShowParamPalette(sec);
	}

	public static void ShowPalette(string sec)
	{
		//IL_0130: Unknown result type (might be due to invalid IL or missing references)
		//IL_013a: Expected Obj, but got Unknown
		try
		{
			if (!string.IsNullOrEmpty(sec))
			{
				palSec = sec;
			}
			if ((DisposableWrapper)(object)pal == (DisposableWrapper)null)
			{
				palHost = new ContentControl();
				palStatus = T("", 10.0, muted, bold: false);
				Grid grid = new Grid();
				grid.Background = bg;
				grid.Margin = new Thickness(8.0);
				grid.LayoutTransform = new ScaleTransform(1.2, 1.2);
				Grid grid2 = grid;
				grid2.RowDefinitions.Add(new RowDefinition());
				grid2.RowDefinitions.Add(new RowDefinition
				{
					Height = GridLength.Auto
				});
				grid2.Children.Add(palHost);
				Grid.SetRow(palStatus, 1);
				grid2.Children.Add(palStatus);
				ElementHost elementHost = new ElementHost();
				elementHost.Dock = DockStyle.Fill;
				elementHost.Child = grid2;
				ElementHost elementHost2 = elementHost;
				// (đã bỏ) refresh khi Enter: dựng lại giao diện đúng lúc bấm nút làm mất click; DispatcherTimer + nút LÀM MỚI đã đủ
				pal = new PaletteSet("PC Khai báo", new Guid("7B3C2E52-9D1A-4F6B-8E0C-2A5D4C1F9B73"));
				pal.Style = (PaletteSetStyles)14;
				pal.MinimumSize = new System.Drawing.Size(520, 400);
				pal.Add("Khai báo", (System.Windows.Forms.Control)elementHost2);
				pal.Size = new System.Drawing.Size(820, 900);
			}
			((Autodesk.AutoCAD.Windows.Window)pal).Visible = true;
			RefreshPalette();
			StartSync();
		}
		catch (Exception ex)
		{
			System.Windows.MessageBox.Show(ex.Message, "PC Tool");
		}
	}

	private static void RefreshPalette()
	{
		if (palHost == null)
		{
			return;
		}
		try
		{
			double off = ((palScroll != null) ? palScroll.VerticalOffset : 0.0);
			palHost.Content = BuildPalette();
			if (palScroll != null && off > 0.0)
			{
				ScrollViewer keep = palScroll;
				palHost.Dispatcher.BeginInvoke(DispatcherPriority.Loaded, (Action)(() =>
				{
					keep.ScrollToVerticalOffset(off);
				}));
			}
		}
		catch (Exception ex)
		{
			if (palStatus != null)
			{
				palStatus.Text = ex.Message;
			}
		}
	}

	private static UIElement BuildPalette()
	{
		List<DeclarationRow> list = ReadDeclarationRows();
		List<DeclarationRow> list2 = new List<DeclarationRow>();
		if (palSec == "ALL")
		{
			list2.AddRange(list);
		}
		else
		{
			string[] array = SectionDecl(palSec);
			foreach (string k in array)
			{
				Func<DeclarationRow, bool> predicate = (DeclarationRow declarationRow2) => declarationRow2.Key == k;
				DeclarationRow declarationRow = list.FirstOrDefault(predicate);
				if (declarationRow != null)
				{
					list2.Add(declarationRow);
				}
			}
		}
		int num = Enumerable.Count(list2, (DeclarationRow r) => (!r.Declared || !r.Valid) && r.Required);
		int num2 = Enumerable.Count(list2, (DeclarationRow r) => r.Declared && r.Valid);
		Grid grid = new Grid();
		grid.RowDefinitions.Add(new RowDefinition
		{
			Height = GridLength.Auto
		});
		grid.RowDefinitions.Add(new RowDefinition());
		StackPanel stackPanel = new StackPanel();
		stackPanel.Margin = new Thickness(0.0, 0.0, 0.0, 6.0);
		StackPanel stackPanel2 = stackPanel;
		TextBlock element = T("KHAI BÁO LAYER · BLOCK", 15.0, teal, bold: true);
		stackPanel2.Children.Add(element);
		WrapPanel wrapPanel = new WrapPanel();
		string[][] array2 = new string[6][]
		{
			new string[2] { "ALL", "TẤT CẢ" },
			new string[2] { "PCCC", "A  PCCC" },
			new string[2] { "PCBC", "B  PCBC" },
			new string[2] { "PCEX", "C  PCEX" },
			new string[2] { "DIM", "D  DIM" },
			new string[2] { "PCXS", "E  MẶT CẮT" }
		};
		foreach (string[] array3 in array2)
		{
			string id = array3[0];
			System.Windows.Controls.Button button = FlatBtn(array3[1], (palSec == id) ? teal : muted);
			if (palSec == id)
			{
				button.BorderBrush = teal;
			}
			button.Click += (object obj, RoutedEventArgs y) =>
			{
				palSec = id;
				RefreshPalette();
			};
			wrapPanel.Children.Add(button);
		}
		System.Windows.Controls.Button button2 = FlatBtn("LÀM MỚI", muted);
		button2.Click += (object obj, RoutedEventArgs y) =>
		{
			RefreshPalette();
		};
		wrapPanel.Children.Add(button2);
		System.Windows.Controls.Button button3 = FlatBtn("BẢNG THÔNG SỐ ›", teal);
		button3.Click += (object obj, RoutedEventArgs y) =>
		{
			ShowParamPalette((palSec == "ALL") ? "PCCC" : palSec);
		};
		wrapPanel.Children.Add(button3);
		stackPanel2.Children.Add(wrapPanel);
		stackPanel2.Children.Add(T(((num > 0) ? ("Còn thiếu " + num + " mục BẮT BUỘC · ") : "Đã đủ mục bắt buộc · ") + "đã khai báo " + num2 + "/" + list2.Count + " mục. Dùng chung với bảng khai báo chung (PCKHAIBAO).", 10.0, (num > 0) ? warn : teal, bold: true));
		stackPanel2.Children.Add(DeclarationHeader());
		Grid.SetRow(stackPanel2, 0);
		grid.Children.Add(stackPanel2);
		StackPanel stackPanel3 = new StackPanel();
		string text = null;
		foreach (DeclarationRow item in list2)
		{
			if (item.Group != text)
			{
				text = item.Group;
				string x;
				if (item.Group == "Layer")
				{
					x = "LAYER";
				}
				else
				{
					x = ((item.Group == "Block") ? "BLOCK" : "THUỘC TÍNH / KIỂU DIM");
				}
				TextBlock textBlock = T(x, 11.0, teal, bold: true);
				textBlock.Margin = new Thickness(2.0, 8.0, 2.0, 3.0);
				stackPanel3.Children.Add(textBlock);
			}
			stackPanel3.Children.Add(DeclarationEntry(item));
		}
		ScrollViewer scrollViewer = new ScrollViewer();
		scrollViewer.Content = stackPanel3;
		scrollViewer.VerticalScrollBarVisibility = ScrollBarVisibility.Auto;
		scrollViewer.HorizontalScrollBarVisibility = ScrollBarVisibility.Disabled;
		palScroll = scrollViewer;
		Grid.SetRow(palScroll, 1);
		grid.Children.Add(palScroll);
		return grid;
	}

	private static UIElement MissingShape()
	{
		return T("✗ không có trong bản vẽ", 9.0, warn, bold: false);
	}

	private static UIElement ActualShape(DeclarationRow r)
	{
		if (!r.Declared || (r.Group != "Layer" && r.Group != "Block"))
		{
			return null;
		}
		Document mdiActiveDocument = Application.DocumentManager.MdiActiveDocument;
		if ((DisposableWrapper)(object)mdiActiveDocument == (DisposableWrapper)null)
		{
			return null;
		}
		try
		{
			WrapPanel wrapPanel = new WrapPanel();
			wrapPanel.Margin = new Thickness(0.0, 1.0, 0.0, 1.0);
			WrapPanel wrapPanel2 = wrapPanel;
			int num = 0;
			OpenCloseTransaction val = mdiActiveDocument.Database.TransactionManager.StartOpenCloseTransaction();
			try
			{
				string[] array = r.Value.Split(new char[1] { '|' }, StringSplitOptions.RemoveEmptyEntries);
				foreach (string text in array)
				{
					if (num++ < 4)
					{
						string name = text.Trim();
						wrapPanel2.Children.Add((r.Group == "Layer") ? LayerSample((Transaction)(object)val, mdiActiveDocument.Database, name) : BlockSample((Transaction)(object)val, mdiActiveDocument.Database, name));
						continue;
					}
					break;
				}
			}
			finally
			{
				((IDisposable)val)?.Dispose();
			}
			return wrapPanel2;
		}
		catch
		{
			return null;
		}
	}

	private static UIElement LayerSample(Transaction tr, Database db, string name)
	{
		//IL_0002: Unknown result type (might be due to invalid IL or missing references)
		//IL_000d: Unknown result type (might be due to invalid IL or missing references)
		//IL_0013: Expected Obj, but got Unknown
		//IL_0025: Unknown result type (might be due to invalid IL or missing references)
		//IL_0030: Unknown result type (might be due to invalid IL or missing references)
		//IL_0036: Expected Obj, but got Unknown
		//IL_0063: Unknown result type (might be due to invalid IL or missing references)
		//IL_006a: Expected I4, but got Unknown
		//IL_0109: Unknown result type (might be due to invalid IL or missing references)
		//IL_0114: Unknown result type (might be due to invalid IL or missing references)
		//IL_011b: Expected Obj, but got Unknown
		LayerTable val = (LayerTable)tr.GetObject(db.LayerTableId, (OpenMode)0);
		if (!((SymbolTable)val).Has(name))
		{
			return MissingShape();
		}
		LayerTableRecord val2 = (LayerTableRecord)tr.GetObject(((SymbolTable)val)[name], (OpenMode)0);
		System.Drawing.Color colorValue = val2.Color.ColorValue;
		SolidColorBrush stroke = new SolidColorBrush(System.Windows.Media.Color.FromRgb(colorValue.R, colorValue.G, colorValue.B));
		int num = (int)val2.LineWeight;
		double num2 = ((num > 0) ? Math.Min(6.0, 1.2 + (double)num / 100.0 * 3.0) : 2.0);
		System.Windows.Shapes.Line line = new System.Windows.Shapes.Line();
		line.X1 = 2.0;
		line.X2 = 98.0;
		line.Y1 = 15.0;
		line.Y2 = 15.0;
		line.Stroke = stroke;
		line.StrokeThickness = num2;
		System.Windows.Shapes.Line line2 = line;
		try
		{
			LinetypeTableRecord val3 = (LinetypeTableRecord)tr.GetObject(val2.LinetypeObjectId, (OpenMode)0);
			int numDashes = val3.NumDashes;
			if (numDashes > 0)
			{
				double num3 = 0.0;
				for (int i = 0; i < numDashes; i++)
				{
					num3 += Math.Abs(val3.DashLengthAt(i));
				}
				if (num3 > 0.0)
				{
					double num4 = 30.0 / num3;
					DoubleCollection doubleCollection = new DoubleCollection();
					for (int j = 0; j < numDashes; j++)
					{
						double val4 = Math.Abs(val3.DashLengthAt(j)) * num4;
						doubleCollection.Add(Math.Max(val4, 0.6) / num2);
					}
					if (numDashes % 2 == 1)
					{
						doubleCollection.Add(1.0);
					}
					line2.StrokeDashArray = doubleCollection;
				}
			}
		}
		catch
		{
		}
		Canvas canvas = new Canvas();
		canvas.Width = 100.0;
		canvas.Height = 30.0;
		Canvas canvas2 = canvas;
		canvas2.Children.Add(line2);
		Border border = new Border();
		border.Width = 104.0;
		border.Height = 32.0;
		border.Margin = new Thickness(0.0, 0.0, 4.0, 0.0);
		border.Child = canvas2;
		border.ToolTip = name;
		return border;
	}

	private static void CollectSegs(Transaction tr, BlockTableRecord btr, Matrix3d m, int depth, List<Seg> segs)
	{
		//IL_0011: Unknown result type (might be due to invalid IL or missing references)
		//IL_0016: Unknown result type (might be due to invalid IL or missing references)
		//IL_0037: Unknown result type (might be due to invalid IL or missing references)
		//IL_00e0: Unknown result type (might be due to invalid IL or missing references)
		//IL_00e3: Unknown result type (might be due to invalid IL or missing references)
		//IL_00e8: Unknown result type (might be due to invalid IL or missing references)
		//IL_00f3: Unknown result type (might be due to invalid IL or missing references)
		//IL_00f8: Unknown result type (might be due to invalid IL or missing references)
		//IL_0108: Unknown result type (might be due to invalid IL or missing references)
		//IL_010b: Unknown result type (might be due to invalid IL or missing references)
		//IL_0110: Unknown result type (might be due to invalid IL or missing references)
		//IL_011b: Unknown result type (might be due to invalid IL or missing references)
		//IL_0120: Unknown result type (might be due to invalid IL or missing references)
		//IL_015d: Unknown result type (might be due to invalid IL or missing references)
		//IL_0160: Unknown result type (might be due to invalid IL or missing references)
		//IL_0165: Unknown result type (might be due to invalid IL or missing references)
		//IL_0180: Unknown result type (might be due to invalid IL or missing references)
		//IL_0185: Unknown result type (might be due to invalid IL or missing references)
		//IL_02e4: Unknown result type (might be due to invalid IL or missing references)
		//IL_02ef: Unknown result type (might be due to invalid IL or missing references)
		//IL_02f6: Expected Obj, but got Unknown
		//IL_02f9: Unknown result type (might be due to invalid IL or missing references)
		//IL_02fc: Unknown result type (might be due to invalid IL or missing references)
		//IL_0301: Unknown result type (might be due to invalid IL or missing references)
		//IL_0270: Unknown result type (might be due to invalid IL or missing references)
		//IL_0275: Unknown result type (might be due to invalid IL or missing references)
		//IL_0279: Unknown result type (might be due to invalid IL or missing references)
		//IL_0206: Unknown result type (might be due to invalid IL or missing references)
		//IL_0209: Unknown result type (might be due to invalid IL or missing references)
		//IL_020e: Unknown result type (might be due to invalid IL or missing references)
		//IL_0229: Unknown result type (might be due to invalid IL or missing references)
		//IL_022e: Unknown result type (might be due to invalid IL or missing references)
		//IL_02b4: Unknown result type (might be due to invalid IL or missing references)
		//IL_02b9: Unknown result type (might be due to invalid IL or missing references)
		//IL_02bd: Unknown result type (might be due to invalid IL or missing references)
		int num = 0;
		BlockTableRecordEnumerator enumerator = btr.GetEnumerator();
		try
		{
			while (enumerator.MoveNext())
			{
				ObjectId current = enumerator.Current;
				if (num++ > 600 || segs.Count > 1500)
				{
					break;
				}
				DBObject val = tr.GetObject(current, (OpenMode)0);
				Entity val2 = (Entity)(object)((val is Entity) ? val : null);
				if ((DisposableWrapper)(object)val2 == (DisposableWrapper)null)
				{
					continue;
				}
				System.Windows.Media.Brush b = System.Windows.Media.Brushes.White;
				int colorIndex = val2.ColorIndex;
				if (colorIndex > 0 && colorIndex < 256)
				{
					System.Drawing.Color colorValue = val2.Color.ColorValue;
					b = new SolidColorBrush(System.Windows.Media.Color.FromRgb(colorValue.R, colorValue.G, colorValue.B));
				}
				Seg seg = new Seg();
				seg.B = b;
				Seg seg2 = seg;
				Autodesk.AutoCAD.DatabaseServices.Line val3 = (Autodesk.AutoCAD.DatabaseServices.Line)(object)((val2 is Autodesk.AutoCAD.DatabaseServices.Line) ? val2 : null);
				Circle val4 = (Circle)(object)((val2 is Circle) ? val2 : null);
				Arc val5 = (Arc)(object)((val2 is Arc) ? val2 : null);
				Autodesk.AutoCAD.DatabaseServices.Polyline val6 = (Autodesk.AutoCAD.DatabaseServices.Polyline)(object)((val2 is Autodesk.AutoCAD.DatabaseServices.Polyline) ? val2 : null);
				BlockReference val7 = (BlockReference)(object)((val2 is BlockReference) ? val2 : null);
				if ((DisposableWrapper)(object)val3 != (DisposableWrapper)null)
				{
					Point3d startPoint = ((Curve)val3).StartPoint;
					double x = startPoint.X;
					Point3d startPoint2 = ((Curve)val3).StartPoint;
					Add(seg2, m, x, startPoint2.Y);
					Point3d endPoint = ((Curve)val3).EndPoint;
					double x2 = endPoint.X;
					Point3d endPoint2 = ((Curve)val3).EndPoint;
					Add(seg2, m, x2, endPoint2.Y);
				}
				else if ((DisposableWrapper)(object)val4 != (DisposableWrapper)null)
				{
					for (int i = 0; i <= 28; i++)
					{
						double num2 = Math.PI * 2.0 * (double)i / 28.0;
						Point3d center = val4.Center;
						double x3 = center.X + val4.Radius * Math.Cos(num2);
						Point3d center2 = val4.Center;
						Add(seg2, m, x3, center2.Y + val4.Radius * Math.Sin(num2));
					}
				}
				else if ((DisposableWrapper)(object)val5 != (DisposableWrapper)null)
				{
					double startAngle = val5.StartAngle;
					double num3 = val5.EndAngle;
					if (num3 <= startAngle)
					{
						num3 += Math.PI * 2.0;
					}
					for (int j = 0; j <= 20; j++)
					{
						double num4 = startAngle + (num3 - startAngle) * (double)j / 20.0;
						Point3d center3 = val5.Center;
						double x4 = center3.X + val5.Radius * Math.Cos(num4);
						Point3d center4 = val5.Center;
						Add(seg2, m, x4, center4.Y + val5.Radius * Math.Sin(num4));
					}
				}
				else if ((DisposableWrapper)(object)val6 != (DisposableWrapper)null)
				{
					for (int k = 0; k < val6.NumberOfVertices; k++)
					{
						Point2d point2dAt = val6.GetPoint2dAt(k);
						Add(seg2, m, point2dAt.X, point2dAt.Y);
					}
					if (val6.Closed && val6.NumberOfVertices > 0)
					{
						Point2d point2dAt2 = val6.GetPoint2dAt(0);
						Add(seg2, m, point2dAt2.X, point2dAt2.Y);
					}
				}
				else if ((DisposableWrapper)(object)val7 != (DisposableWrapper)null && depth < 2)
				{
					try
					{
						BlockTableRecord btr2 = (BlockTableRecord)tr.GetObject(val7.BlockTableRecord, (OpenMode)0);
						CollectSegs(tr, btr2, m * val7.BlockTransform, depth + 1, segs);
					}
					catch
					{
					}
					continue;
				}
				if (seg2.P.Count >= 2)
				{
					segs.Add(seg2);
				}
			}
		}
		finally
		{
			((IDisposable)enumerator)?.Dispose();
		}
	}

	private static void Add(Seg sg, Matrix3d m, double x, double y)
	{
		//IL_000b: Unknown result type (might be due to invalid IL or missing references)
		//IL_0010: Unknown result type (might be due to invalid IL or missing references)
		//IL_0013: Unknown result type (might be due to invalid IL or missing references)
		//IL_0014: Unknown result type (might be due to invalid IL or missing references)
		//IL_0019: Unknown result type (might be due to invalid IL or missing references)
		Point3d val = new Point3d(x, y, 0.0);
		Point3d val2 = val.TransformBy(m);
		sg.P.Add(new double[2] { val2.X, val2.Y });
	}

	private static UIElement BlockSample(Transaction tr, Database db, string name)
	{
		//IL_0002: Unknown result type (might be due to invalid IL or missing references)
		//IL_000d: Unknown result type (might be due to invalid IL or missing references)
		//IL_0013: Expected Obj, but got Unknown
		//IL_0025: Unknown result type (might be due to invalid IL or missing references)
		//IL_0030: Unknown result type (might be due to invalid IL or missing references)
		//IL_0036: Expected Obj, but got Unknown
		//IL_003e: Unknown result type (might be due to invalid IL or missing references)
		BlockTable val = (BlockTable)tr.GetObject(db.BlockTableId, (OpenMode)0);
		if (!((SymbolTable)val).Has(name))
		{
			return MissingShape();
		}
		BlockTableRecord btr = (BlockTableRecord)tr.GetObject(((SymbolTable)val)[name], (OpenMode)0);
		List<Seg> list = new List<Seg>();
		CollectSegs(tr, btr, Matrix3d.Identity, 0, list);
		if (list.Count == 0)
		{
			return T("(block không có nét vẽ)", 9.0, muted, bold: false);
		}
		double num = double.MaxValue;
		double num2 = double.MaxValue;
		double num3 = double.MinValue;
		double num4 = double.MinValue;
		foreach (Seg item in list)
		{
			foreach (double[] item2 in item.P)
			{
				num = Math.Min(num, item2[0]);
				num3 = Math.Max(num3, item2[0]);
				num2 = Math.Min(num2, item2[1]);
				num4 = Math.Max(num4, item2[1]);
			}
		}
		double num5 = Math.Max(num3 - num, 1E-09);
		double num6 = Math.Max(num4 - num2, 1E-09);
		double num7 = Math.Min(92.0 / num5, 34.0 / num6);
		double num8 = (100.0 - num5 * num7) / 2.0;
		double num9 = (40.0 - num6 * num7) / 2.0;
		Canvas canvas = new Canvas();
		canvas.Width = 100.0;
		canvas.Height = 40.0;
		Canvas canvas2 = canvas;
		foreach (Seg item3 in list)
		{
			PointCollection pointCollection = new PointCollection();
			foreach (double[] item4 in item3.P)
			{
				pointCollection.Add(new System.Windows.Point(num8 + (item4[0] - num) * num7, 40.0 - num9 - (item4[1] - num2) * num7));
			}
			canvas2.Children.Add(new System.Windows.Shapes.Polyline
			{
				Points = pointCollection,
				Stroke = item3.B,
				StrokeThickness = 1.3,
				StrokeLineJoin = PenLineJoin.Round
			});
		}
		Border border = new Border();
		border.Width = 104.0;
		border.Height = 44.0;
		border.Margin = new Thickness(0.0, 0.0, 4.0, 0.0);
		border.Child = canvas2;
		border.ToolTip = name;
		return border;
	}

	public static void ShowParamPalette(string sec)
	{
		//IL_010d: Unknown result type (might be due to invalid IL or missing references)
		//IL_0117: Expected Obj, but got Unknown
		try
		{
			if (!string.IsNullOrEmpty(sec))
			{
				parSec = sec;
			}
			if ((DisposableWrapper)(object)par == (DisposableWrapper)null)
			{
				parHost = new ContentControl();
				parStatus = T("", 10.0, muted, bold: false);
				Grid grid = new Grid();
				grid.Background = bg;
				grid.Margin = new Thickness(8.0);
				grid.LayoutTransform = new ScaleTransform(1.2, 1.2);
				Grid grid2 = grid;
				grid2.RowDefinitions.Add(new RowDefinition());
				grid2.RowDefinitions.Add(new RowDefinition
				{
					Height = GridLength.Auto
				});
				grid2.Children.Add(parHost);
				Grid.SetRow(parStatus, 1);
				grid2.Children.Add(parStatus);
				ElementHost elementHost = new ElementHost();
				elementHost.Dock = DockStyle.Fill;
				elementHost.Child = grid2;
				ElementHost elementHost2 = elementHost;
				par = new PaletteSet("PC Thông số", new Guid("3E8A41D7-5B26-4C09-A1F3-6D72B0E94C58"));
				par.Style = (PaletteSetStyles)14;
				par.MinimumSize = new System.Drawing.Size(520, 400);
				par.Add("Thông số", (System.Windows.Forms.Control)elementHost2);
				par.Size = new System.Drawing.Size(820, 900);
			}
			((Autodesk.AutoCAD.Windows.Window)par).Visible = true;
			RefreshParam();
		}
		catch (Exception ex)
		{
			System.Windows.MessageBox.Show(ex.Message, "PC Tool");
		}
	}

	private static void RefreshParam()
	{
		if (parHost == null)
		{
			return;
		}
		try
		{
			double off = ((parScroll != null) ? parScroll.VerticalOffset : 0.0);
			parHost.Content = BuildParam();
			if (parScroll != null && off > 0.0)
			{
				ScrollViewer keep = parScroll;
				parHost.Dispatcher.BeginInvoke(DispatcherPriority.Loaded, (Action)(() =>
				{
					keep.ScrollToVerticalOffset(off);
				}));
			}
		}
		catch (Exception ex)
		{
			tableMode = false;
			paramScope = null;
			if (parStatus != null)
			{
				parStatus.Text = ex.Message;
			}
		}
	}

	private static UIElement BuildParam()
	{
		tableMode = false;
		paramScope = null;
		Grid grid = new Grid();
		grid.RowDefinitions.Add(new RowDefinition
		{
			Height = GridLength.Auto
		});
		grid.RowDefinitions.Add(new RowDefinition());
		StackPanel stackPanel = new StackPanel();
		stackPanel.Margin = new Thickness(0.0, 0.0, 0.0, 6.0);
		StackPanel stackPanel2 = stackPanel;
		stackPanel2.Children.Add(T("BẢNG THÔNG SỐ · " + SecTitle(parSec), 15.0, teal, bold: true));
		WrapPanel wrapPanel = new WrapPanel();
		string[][] array = new string[5][]
		{
			new string[2] { "PCCC", "A  PCCC" },
			new string[2] { "PCBC", "B  PCBC" },
			new string[2] { "PCEX", "C  PCEX" },
			new string[2] { "DIM", "D  DIM" },
			new string[2] { "PCXS", "E  MẶT CẮT" }
		};
		foreach (string[] array2 in array)
		{
			string id = array2[0];
			System.Windows.Controls.Button button = FlatBtn(array2[1], (parSec == id) ? teal : muted);
			if (parSec == id)
			{
				button.BorderBrush = teal;
			}
			button.Click += (object x, RoutedEventArgs y) =>
			{
				parSec = id;
				parScroll = null;
				RefreshParam();
			};
			wrapPanel.Children.Add(button);
		}
		System.Windows.Controls.Button button2 = FlatBtn("‹ BẢNG KHAI BÁO", teal);
		button2.Click += (object x, RoutedEventArgs y) =>
		{
			ShowPalette(null);
		};
		wrapPanel.Children.Add(button2);
		stackPanel2.Children.Add(wrapPanel);
		stackPanel2.Children.Add(T("Sửa là tự lưu; các nút chạy trong từng khối dùng đúng giá trị này. Chạy tính năng xong có thể để palette mở và tiếp tục chỉnh.", 10.0, muted, bold: false));
		Grid.SetRow(stackPanel2, 0);
		grid.Children.Add(stackPanel2);
		StackPanel stackPanel3 = new StackPanel();
		if (parSec != "DIM")
		{
			BuildingBar(stackPanel3, () =>
			{
				RefreshParam();
			});
		}
		if (parSec == "DIM")
		{
			DimTable(stackPanel3);
		}
		else
		{
			List<Action<bool>> sink = new List<Action<bool>>();
			WrapPanel wrapPanel2 = new WrapPanel();
			System.Windows.Controls.Button button3 = FlatBtn("THU GỌN TẤT CẢ", muted);
			button3.Click += (object x, RoutedEventArgs y) =>
			{
				foreach (Action<bool> item in sink)
				{
					item(obj: false);
				}
			};
			System.Windows.Controls.Button button4 = FlatBtn("MỞ RỘNG TẤT CẢ", teal);
			button4.Click += (object x, RoutedEventArgs y) =>
			{
				foreach (Action<bool> item2 in sink)
				{
					item2(obj: true);
				}
			};
			wrapPanel2.Children.Add(button3);
			wrapPanel2.Children.Add(button4);
			stackPanel3.Children.Add(wrapPanel2);
			foreach (Block item3 in SectionBlocks(parSec))
			{
				stackPanel3.Children.Add(BlockView(item3, sink));
			}
		}
		ScrollViewer scrollViewer = new ScrollViewer();
		scrollViewer.Content = stackPanel3;
		scrollViewer.VerticalScrollBarVisibility = ScrollBarVisibility.Auto;
		scrollViewer.HorizontalScrollBarVisibility = ScrollBarVisibility.Disabled;
		parScroll = scrollViewer;
		Grid.SetRow(parScroll, 1);
		grid.Children.Add(parScroll);
		return grid;
	}

	public static System.Windows.Window Make()
	{
		pubMode = RegGet("UI_pub") == "1";
		bldKho = !pubMode && RegGet("UI_kho") == "1";
		List<string> missingAtStart = MissingLisp(bundledSharedPath);
		if (string.IsNullOrEmpty(pcSharedPath) && missingAtStart.Count == 0)
		{
			pcSharedPath = bundledSharedPath;
		}
		Grid grid = new Grid();
		grid.Background = bg;
		grid.Margin = new Thickness(14.0);
		Grid grid2 = grid;
		grid2.RowDefinitions.Add(new RowDefinition());
		grid2.RowDefinitions.Add(new RowDefinition
		{
			Height = GridLength.Auto
		});
		host = new ContentControl();
		grid2.Children.Add(host);
		status = T((pcSharedPath != null) ? "Đã thấy PC_Shared.lsp, PC_Xuong.lsp, PC_CongCong.lsp. Lệnh sẽ tự nạp và chọn loại theo ô Loại hình công trình." : ("Thiếu file LISP cạnh DLL: " + string.Join(", ", missingAtStart) + ". Bấm NẠP để chọn PC_Shared.lsp."), 10.0, muted, bold: false);
		Grid.SetRow(status, 1);
		grid2.Children.Add(status);
		System.Windows.Window window = new System.Windows.Window();
		window.Title = "PC Tool | Bảng chọn";
		window.Width = 600.0;
		window.Height = 700.0;
		window.MinWidth = 520.0;
		window.MinHeight = 420.0;
		window.MaxWidth = 680.0;
		window.WindowStartupLocation = WindowStartupLocation.CenterScreen;
		window.Background = bg;
		window.Content = grid2;
		window.FontFamily = new System.Windows.Media.FontFamily("Segoe UI");
		window.ResizeMode = ResizeMode.CanResizeWithGrip;
		Ui.window = window;
		Ui.window.Activated += (object s, EventArgs e) =>
		{
			RefreshIfShown();
		};
		ShowHome();
		StartSync();
		return Ui.window;
	}
}

public class Plugin : IExtensionApplication
{
	private static System.Windows.Window win;

	public void Initialize()
	{
	}

	public void Terminate()
	{
	}

	// Goi file cai dat (dat ngay trong thu muc goc cua bo DTP Tool luc cai) de go cai dat / cai lai.
	// Khong tu xoa chinh minh trong luc dang chay trong AutoCAD vi file DLL dang bi khoa.
	[CommandMethod("DTPGO")]
	public void Uninstall()
	{
		try
		{
			string here = System.IO.Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location);
			string setupExe = System.IO.Path.Combine(here, "..", "..", "DTPTool-Setup.exe");
			setupExe = System.IO.Path.GetFullPath(setupExe);
			if (File.Exists(setupExe))
			{
				System.Diagnostics.Process.Start(setupExe, "-uninstall");
			}
			else
			{
				System.Windows.MessageBox.Show(
					"Khong tim thay DTPTool-Setup.exe.\nHay chay lai file cai dat (DTPTool-Setup.exe) va bam GO CAI DAT.",
					"DTP Tool", MessageBoxButton.OK, MessageBoxImage.Information);
			}
		}
		catch (Exception ex)
		{
			System.Windows.MessageBox.Show("Khong mo duoc trinh go cai dat: " + ex.Message, "DTP Tool");
		}
	}

	[CommandMethod("PCLPAL")]
	public void Pal()
	{
		Ui.ShowPalette("ALL");
	}

	[CommandMethod("PCLPAR")]
	public void Par()
	{
		Ui.ShowParamPalette("PCCC");
	}

	[CommandMethod("PCLPARBC")]
	public void ParFireAlarm()
	{
		Ui.ShowParamPalette("PCBC");
	}

	[CommandMethod("PCLBEAM")]
	public void BeamSettings()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenBeamSettings();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLPAREX")]
	public void ParExitEmergency()
	{
		Ui.ShowParamPalette("PCEX");
	}

	[CommandMethod("PCLSETUP")]
	public void Setup()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenSetup();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLDIM")]
	public void Dim()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenDim();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLISOSET")]
	public void IsoSetup()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenIsoSettingsOnly();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLXSECSPK")]
	public void SectionSprinkler()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenSectionSettings();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLXSEC")]
	public void SectionBasic()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenSectionBasicSettings();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLXSETSPK")]
	public void SectionSprinklerSettings()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenSectionSprinklerSettings();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLXSECDIM")]
	public void SectionDim()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Ui.OpenSectionDimSettings();
		Application.ShowModelessWindow(win);
		win.Activate();
	}

	[CommandMethod("PCLPICKH")]
	public void PickSectionHeights()
	{
		// ẩn bảng khi pick để không che bản vẽ
		bool hidden = win != null && win.IsVisible;
		if (hidden)
		{
			win.Hide();
		}
		try
		{
			Ui.PickSectionHeights();
		}
		finally
		{
			if (hidden && win != null)
			{
				win.Show();
			}
		}
	}

	[CommandMethod("DTPTOOL")]
	public void Show()
	{
		if (win == null)
		{
			win = Ui.Make();
			win.Closed += (object s, EventArgs e) =>
			{
				win = null;
			};
		}
		Application.ShowModelessWindow(win);
		win.Activate();
	}
}
