module Data.Language where

import Prelude

import Control.Monad.Except (throwError)
import Data.Enum (class Enum, class BoundedEnum, Cardinality(..), enumFromTo)
import Data.Maybe (Maybe(..))
import Foreign (ForeignError(..))
import Yoga.JSON (class ReadForeign, class WriteForeign, readImpl, writeImpl)

data Language
  = Afar
  | Abkhaz
  | Avestan
  | Afrikaans
  | Akan
  | Amharic
  | Aragonese
  | Arabic
  | Assamese
  | Avaric
  | Aymara
  | Azerbaijani
  | Bashkir
  | Belarusian
  | Bulgarian
  | Bihari
  | Bislama
  | Bambara
  | BengaliBangla
  | TibetanStandardTibetanCentral
  | Breton
  | Bosnian
  | Catalan
  | Chechen
  | Chamorro
  | Corsican
  | Cree
  | Czech
  | OldChurchSlavonicChurchSlavonicOldBulgarian
  | Chuvash
  | Welsh
  | Danish
  | German
  | DivehiDhivehiMaldivian
  | Dzongkha
  | Ewe
  | GreekModern
  | English
  | Esperanto
  | Spanish
  | Estonian
  | Basque
  | PersianFarsi
  | FulaFulahPulaarPular
  | Finnish
  | Fijian
  | Faroese
  | French
  | WesternFrisian
  | Irish
  | ScottishGaelicGaelic
  | Galician
  | Guarani
  | Gujarati
  | Manx
  | Hausa
  | HebrewModern
  | Hindi
  | HiriMotu
  | Croatian
  | HaitianHaitianCreole
  | Hungarian
  | Armenian
  | Herero
  | Interlingua
  | Indonesian
  | Interlingue
  | Igbo
  | Nuosu
  | Inupiaq
  | Ido
  | Icelandic
  | Italian
  | Inuktitut
  | Japanese
  | Javanese
  | Georgian
  | Kongo
  | KikuyuGikuyu
  | KwanyamaKuanyama
  | Kazakh
  | KalaallisutGreenlandic
  | Khmer
  | Kannada
  | Korean
  | Kanuri
  | Kashmiri
  | Kurdish
  | Komi
  | Cornish
  | Kyrgyz
  | Latin
  | LuxembourgishLetzeburgesch
  | Ganda
  | LimburgishLimburganLimburger
  | Lingala
  | Lao
  | Lithuanian
  | LubaKatanga
  | Latvian
  | Malagasy
  | Marshallese
  | Maori
  | Macedonian
  | Malayalam
  | Mongolian
  | MarathiMarathi
  | Malay
  | Maltese
  | Burmese
  | Nauruan
  | NorwegianBokmal
  | NorthernNdebele
  | Nepali
  | Ndonga
  | Dutch
  | NorwegianNynorsk
  | Norwegian
  | SouthernNdebele
  | NavajoNavaho
  | ChichewaChewaNyanja
  | Occitan
  | OjibweOjibwa
  | Oromo
  | Oriya
  | OssetianOssetic
  | EasternPunjabi
  | Pali
  | Polish
  | PashtoPushto
  | Portuguese
  | Quechua
  | Romansh
  | Kirundi
  | Romanian
  | Russian
  | Kinyarwanda
  | SanskritSamskrta
  | Sardinian
  | Sindhi
  | NorthernSami
  | Sango
  | SinhaleseSinhala
  | Slovak
  | Slovene
  | Samoan
  | Shona
  | Somali
  | Albanian
  | Serbian
  | Swati
  | SouthernSotho
  | Sundanese
  | Swedish
  | Swahili
  | Tamil
  | Telugu
  | Tajik
  | Thai
  | Tigrinya
  | Turkmen
  | Tagalog
  | Tswana
  | TongaTongaIslands
  | Turkish
  | Tsonga
  | Tatar
  | Twi
  | Tahitian
  | Uyghur
  | Ukrainian
  | Urdu
  | Uzbek
  | Venda
  | Vietnamese
  | Volapuk
  | Walloon
  | Wolof
  | Xhosa
  | Yiddish
  | Yoruba
  | ZhuangChuang
  | Chinese
  | Zulu

derive instance Eq Language
derive instance Ord Language

instance Show Language where
  show = toCode

instance Bounded Language where
  bottom = Afar
  top = Zulu

instance Enum Language where
  succ = case _ of
    Afar -> Just Abkhaz
    Abkhaz -> Just Avestan
    Avestan -> Just Afrikaans
    Afrikaans -> Just Akan
    Akan -> Just Amharic
    Amharic -> Just Aragonese
    Aragonese -> Just Arabic
    Arabic -> Just Assamese
    Assamese -> Just Avaric
    Avaric -> Just Aymara
    Aymara -> Just Azerbaijani
    Azerbaijani -> Just Bashkir
    Bashkir -> Just Belarusian
    Belarusian -> Just Bulgarian
    Bulgarian -> Just Bihari
    Bihari -> Just Bislama
    Bislama -> Just Bambara
    Bambara -> Just BengaliBangla
    BengaliBangla -> Just TibetanStandardTibetanCentral
    TibetanStandardTibetanCentral -> Just Breton
    Breton -> Just Bosnian
    Bosnian -> Just Catalan
    Catalan -> Just Chechen
    Chechen -> Just Chamorro
    Chamorro -> Just Corsican
    Corsican -> Just Cree
    Cree -> Just Czech
    Czech -> Just OldChurchSlavonicChurchSlavonicOldBulgarian
    OldChurchSlavonicChurchSlavonicOldBulgarian -> Just Chuvash
    Chuvash -> Just Welsh
    Welsh -> Just Danish
    Danish -> Just German
    German -> Just DivehiDhivehiMaldivian
    DivehiDhivehiMaldivian -> Just Dzongkha
    Dzongkha -> Just Ewe
    Ewe -> Just GreekModern
    GreekModern -> Just English
    English -> Just Esperanto
    Esperanto -> Just Spanish
    Spanish -> Just Estonian
    Estonian -> Just Basque
    Basque -> Just PersianFarsi
    PersianFarsi -> Just FulaFulahPulaarPular
    FulaFulahPulaarPular -> Just Finnish
    Finnish -> Just Fijian
    Fijian -> Just Faroese
    Faroese -> Just French
    French -> Just WesternFrisian
    WesternFrisian -> Just Irish
    Irish -> Just ScottishGaelicGaelic
    ScottishGaelicGaelic -> Just Galician
    Galician -> Just Guarani
    Guarani -> Just Gujarati
    Gujarati -> Just Manx
    Manx -> Just Hausa
    Hausa -> Just HebrewModern
    HebrewModern -> Just Hindi
    Hindi -> Just HiriMotu
    HiriMotu -> Just Croatian
    Croatian -> Just HaitianHaitianCreole
    HaitianHaitianCreole -> Just Hungarian
    Hungarian -> Just Armenian
    Armenian -> Just Herero
    Herero -> Just Interlingua
    Interlingua -> Just Indonesian
    Indonesian -> Just Interlingue
    Interlingue -> Just Igbo
    Igbo -> Just Nuosu
    Nuosu -> Just Inupiaq
    Inupiaq -> Just Ido
    Ido -> Just Icelandic
    Icelandic -> Just Italian
    Italian -> Just Inuktitut
    Inuktitut -> Just Japanese
    Japanese -> Just Javanese
    Javanese -> Just Georgian
    Georgian -> Just Kongo
    Kongo -> Just KikuyuGikuyu
    KikuyuGikuyu -> Just KwanyamaKuanyama
    KwanyamaKuanyama -> Just Kazakh
    Kazakh -> Just KalaallisutGreenlandic
    KalaallisutGreenlandic -> Just Khmer
    Khmer -> Just Kannada
    Kannada -> Just Korean
    Korean -> Just Kanuri
    Kanuri -> Just Kashmiri
    Kashmiri -> Just Kurdish
    Kurdish -> Just Komi
    Komi -> Just Cornish
    Cornish -> Just Kyrgyz
    Kyrgyz -> Just Latin
    Latin -> Just LuxembourgishLetzeburgesch
    LuxembourgishLetzeburgesch -> Just Ganda
    Ganda -> Just LimburgishLimburganLimburger
    LimburgishLimburganLimburger -> Just Lingala
    Lingala -> Just Lao
    Lao -> Just Lithuanian
    Lithuanian -> Just LubaKatanga
    LubaKatanga -> Just Latvian
    Latvian -> Just Malagasy
    Malagasy -> Just Marshallese
    Marshallese -> Just Maori
    Maori -> Just Macedonian
    Macedonian -> Just Malayalam
    Malayalam -> Just Mongolian
    Mongolian -> Just MarathiMarathi
    MarathiMarathi -> Just Malay
    Malay -> Just Maltese
    Maltese -> Just Burmese
    Burmese -> Just Nauruan
    Nauruan -> Just NorwegianBokmal
    NorwegianBokmal -> Just NorthernNdebele
    NorthernNdebele -> Just Nepali
    Nepali -> Just Ndonga
    Ndonga -> Just Dutch
    Dutch -> Just NorwegianNynorsk
    NorwegianNynorsk -> Just Norwegian
    Norwegian -> Just SouthernNdebele
    SouthernNdebele -> Just NavajoNavaho
    NavajoNavaho -> Just ChichewaChewaNyanja
    ChichewaChewaNyanja -> Just Occitan
    Occitan -> Just OjibweOjibwa
    OjibweOjibwa -> Just Oromo
    Oromo -> Just Oriya
    Oriya -> Just OssetianOssetic
    OssetianOssetic -> Just EasternPunjabi
    EasternPunjabi -> Just Pali
    Pali -> Just Polish
    Polish -> Just PashtoPushto
    PashtoPushto -> Just Portuguese
    Portuguese -> Just Quechua
    Quechua -> Just Romansh
    Romansh -> Just Kirundi
    Kirundi -> Just Romanian
    Romanian -> Just Russian
    Russian -> Just Kinyarwanda
    Kinyarwanda -> Just SanskritSamskrta
    SanskritSamskrta -> Just Sardinian
    Sardinian -> Just Sindhi
    Sindhi -> Just NorthernSami
    NorthernSami -> Just Sango
    Sango -> Just SinhaleseSinhala
    SinhaleseSinhala -> Just Slovak
    Slovak -> Just Slovene
    Slovene -> Just Samoan
    Samoan -> Just Shona
    Shona -> Just Somali
    Somali -> Just Albanian
    Albanian -> Just Serbian
    Serbian -> Just Swati
    Swati -> Just SouthernSotho
    SouthernSotho -> Just Sundanese
    Sundanese -> Just Swedish
    Swedish -> Just Swahili
    Swahili -> Just Tamil
    Tamil -> Just Telugu
    Telugu -> Just Tajik
    Tajik -> Just Thai
    Thai -> Just Tigrinya
    Tigrinya -> Just Turkmen
    Turkmen -> Just Tagalog
    Tagalog -> Just Tswana
    Tswana -> Just TongaTongaIslands
    TongaTongaIslands -> Just Turkish
    Turkish -> Just Tsonga
    Tsonga -> Just Tatar
    Tatar -> Just Twi
    Twi -> Just Tahitian
    Tahitian -> Just Uyghur
    Uyghur -> Just Ukrainian
    Ukrainian -> Just Urdu
    Urdu -> Just Uzbek
    Uzbek -> Just Venda
    Venda -> Just Vietnamese
    Vietnamese -> Just Volapuk
    Volapuk -> Just Walloon
    Walloon -> Just Wolof
    Wolof -> Just Xhosa
    Xhosa -> Just Yiddish
    Yiddish -> Just Yoruba
    Yoruba -> Just ZhuangChuang
    ZhuangChuang -> Just Chinese
    Chinese -> Just Zulu
    Zulu -> Nothing
  pred = case _ of
    Afar -> Nothing
    Abkhaz -> Just Afar
    Avestan -> Just Abkhaz
    Afrikaans -> Just Avestan
    Akan -> Just Afrikaans
    Amharic -> Just Akan
    Aragonese -> Just Amharic
    Arabic -> Just Aragonese
    Assamese -> Just Arabic
    Avaric -> Just Assamese
    Aymara -> Just Avaric
    Azerbaijani -> Just Aymara
    Bashkir -> Just Azerbaijani
    Belarusian -> Just Bashkir
    Bulgarian -> Just Belarusian
    Bihari -> Just Bulgarian
    Bislama -> Just Bihari
    Bambara -> Just Bislama
    BengaliBangla -> Just Bambara
    TibetanStandardTibetanCentral -> Just BengaliBangla
    Breton -> Just TibetanStandardTibetanCentral
    Bosnian -> Just Breton
    Catalan -> Just Bosnian
    Chechen -> Just Catalan
    Chamorro -> Just Chechen
    Corsican -> Just Chamorro
    Cree -> Just Corsican
    Czech -> Just Cree
    OldChurchSlavonicChurchSlavonicOldBulgarian -> Just Czech
    Chuvash -> Just OldChurchSlavonicChurchSlavonicOldBulgarian
    Welsh -> Just Chuvash
    Danish -> Just Welsh
    German -> Just Danish
    DivehiDhivehiMaldivian -> Just German
    Dzongkha -> Just DivehiDhivehiMaldivian
    Ewe -> Just Dzongkha
    GreekModern -> Just Ewe
    English -> Just GreekModern
    Esperanto -> Just English
    Spanish -> Just Esperanto
    Estonian -> Just Spanish
    Basque -> Just Estonian
    PersianFarsi -> Just Basque
    FulaFulahPulaarPular -> Just PersianFarsi
    Finnish -> Just FulaFulahPulaarPular
    Fijian -> Just Finnish
    Faroese -> Just Fijian
    French -> Just Faroese
    WesternFrisian -> Just French
    Irish -> Just WesternFrisian
    ScottishGaelicGaelic -> Just Irish
    Galician -> Just ScottishGaelicGaelic
    Guarani -> Just Galician
    Gujarati -> Just Guarani
    Manx -> Just Gujarati
    Hausa -> Just Manx
    HebrewModern -> Just Hausa
    Hindi -> Just HebrewModern
    HiriMotu -> Just Hindi
    Croatian -> Just HiriMotu
    HaitianHaitianCreole -> Just Croatian
    Hungarian -> Just HaitianHaitianCreole
    Armenian -> Just Hungarian
    Herero -> Just Armenian
    Interlingua -> Just Herero
    Indonesian -> Just Interlingua
    Interlingue -> Just Indonesian
    Igbo -> Just Interlingue
    Nuosu -> Just Igbo
    Inupiaq -> Just Nuosu
    Ido -> Just Inupiaq
    Icelandic -> Just Ido
    Italian -> Just Icelandic
    Inuktitut -> Just Italian
    Japanese -> Just Inuktitut
    Javanese -> Just Japanese
    Georgian -> Just Javanese
    Kongo -> Just Georgian
    KikuyuGikuyu -> Just Kongo
    KwanyamaKuanyama -> Just KikuyuGikuyu
    Kazakh -> Just KwanyamaKuanyama
    KalaallisutGreenlandic -> Just Kazakh
    Khmer -> Just KalaallisutGreenlandic
    Kannada -> Just Khmer
    Korean -> Just Kannada
    Kanuri -> Just Korean
    Kashmiri -> Just Kanuri
    Kurdish -> Just Kashmiri
    Komi -> Just Kurdish
    Cornish -> Just Komi
    Kyrgyz -> Just Cornish
    Latin -> Just Kyrgyz
    LuxembourgishLetzeburgesch -> Just Latin
    Ganda -> Just LuxembourgishLetzeburgesch
    LimburgishLimburganLimburger -> Just Ganda
    Lingala -> Just LimburgishLimburganLimburger
    Lao -> Just Lingala
    Lithuanian -> Just Lao
    LubaKatanga -> Just Lithuanian
    Latvian -> Just LubaKatanga
    Malagasy -> Just Latvian
    Marshallese -> Just Malagasy
    Maori -> Just Marshallese
    Macedonian -> Just Maori
    Malayalam -> Just Macedonian
    Mongolian -> Just Malayalam
    MarathiMarathi -> Just Mongolian
    Malay -> Just MarathiMarathi
    Maltese -> Just Malay
    Burmese -> Just Maltese
    Nauruan -> Just Burmese
    NorwegianBokmal -> Just Nauruan
    NorthernNdebele -> Just NorwegianBokmal
    Nepali -> Just NorthernNdebele
    Ndonga -> Just Nepali
    Dutch -> Just Ndonga
    NorwegianNynorsk -> Just Dutch
    Norwegian -> Just NorwegianNynorsk
    SouthernNdebele -> Just Norwegian
    NavajoNavaho -> Just SouthernNdebele
    ChichewaChewaNyanja -> Just NavajoNavaho
    Occitan -> Just ChichewaChewaNyanja
    OjibweOjibwa -> Just Occitan
    Oromo -> Just OjibweOjibwa
    Oriya -> Just Oromo
    OssetianOssetic -> Just Oriya
    EasternPunjabi -> Just OssetianOssetic
    Pali -> Just EasternPunjabi
    Polish -> Just Pali
    PashtoPushto -> Just Polish
    Portuguese -> Just PashtoPushto
    Quechua -> Just Portuguese
    Romansh -> Just Quechua
    Kirundi -> Just Romansh
    Romanian -> Just Kirundi
    Russian -> Just Romanian
    Kinyarwanda -> Just Russian
    SanskritSamskrta -> Just Kinyarwanda
    Sardinian -> Just SanskritSamskrta
    Sindhi -> Just Sardinian
    NorthernSami -> Just Sindhi
    Sango -> Just NorthernSami
    SinhaleseSinhala -> Just Sango
    Slovak -> Just SinhaleseSinhala
    Slovene -> Just Slovak
    Samoan -> Just Slovene
    Shona -> Just Samoan
    Somali -> Just Shona
    Albanian -> Just Somali
    Serbian -> Just Albanian
    Swati -> Just Serbian
    SouthernSotho -> Just Swati
    Sundanese -> Just SouthernSotho
    Swedish -> Just Sundanese
    Swahili -> Just Swedish
    Tamil -> Just Swahili
    Telugu -> Just Tamil
    Tajik -> Just Telugu
    Thai -> Just Tajik
    Tigrinya -> Just Thai
    Turkmen -> Just Tigrinya
    Tagalog -> Just Turkmen
    Tswana -> Just Tagalog
    TongaTongaIslands -> Just Tswana
    Turkish -> Just TongaTongaIslands
    Tsonga -> Just Turkish
    Tatar -> Just Tsonga
    Twi -> Just Tatar
    Tahitian -> Just Twi
    Uyghur -> Just Tahitian
    Ukrainian -> Just Uyghur
    Urdu -> Just Ukrainian
    Uzbek -> Just Urdu
    Venda -> Just Uzbek
    Vietnamese -> Just Venda
    Volapuk -> Just Vietnamese
    Walloon -> Just Volapuk
    Wolof -> Just Walloon
    Xhosa -> Just Wolof
    Yiddish -> Just Xhosa
    Yoruba -> Just Yiddish
    ZhuangChuang -> Just Yoruba
    Chinese -> Just ZhuangChuang
    Zulu -> Just Chinese

instance BoundedEnum Language where
  cardinality = Cardinality 184
  toEnum = case _ of
    0 -> Just Afar
    1 -> Just Abkhaz
    2 -> Just Avestan
    3 -> Just Afrikaans
    4 -> Just Akan
    5 -> Just Amharic
    6 -> Just Aragonese
    7 -> Just Arabic
    8 -> Just Assamese
    9 -> Just Avaric
    10 -> Just Aymara
    11 -> Just Azerbaijani
    12 -> Just Bashkir
    13 -> Just Belarusian
    14 -> Just Bulgarian
    15 -> Just Bihari
    16 -> Just Bislama
    17 -> Just Bambara
    18 -> Just BengaliBangla
    19 -> Just TibetanStandardTibetanCentral
    20 -> Just Breton
    21 -> Just Bosnian
    22 -> Just Catalan
    23 -> Just Chechen
    24 -> Just Chamorro
    25 -> Just Corsican
    26 -> Just Cree
    27 -> Just Czech
    28 -> Just OldChurchSlavonicChurchSlavonicOldBulgarian
    29 -> Just Chuvash
    30 -> Just Welsh
    31 -> Just Danish
    32 -> Just German
    33 -> Just DivehiDhivehiMaldivian
    34 -> Just Dzongkha
    35 -> Just Ewe
    36 -> Just GreekModern
    37 -> Just English
    38 -> Just Esperanto
    39 -> Just Spanish
    40 -> Just Estonian
    41 -> Just Basque
    42 -> Just PersianFarsi
    43 -> Just FulaFulahPulaarPular
    44 -> Just Finnish
    45 -> Just Fijian
    46 -> Just Faroese
    47 -> Just French
    48 -> Just WesternFrisian
    49 -> Just Irish
    50 -> Just ScottishGaelicGaelic
    51 -> Just Galician
    52 -> Just Guarani
    53 -> Just Gujarati
    54 -> Just Manx
    55 -> Just Hausa
    56 -> Just HebrewModern
    57 -> Just Hindi
    58 -> Just HiriMotu
    59 -> Just Croatian
    60 -> Just HaitianHaitianCreole
    61 -> Just Hungarian
    62 -> Just Armenian
    63 -> Just Herero
    64 -> Just Interlingua
    65 -> Just Indonesian
    66 -> Just Interlingue
    67 -> Just Igbo
    68 -> Just Nuosu
    69 -> Just Inupiaq
    70 -> Just Ido
    71 -> Just Icelandic
    72 -> Just Italian
    73 -> Just Inuktitut
    74 -> Just Japanese
    75 -> Just Javanese
    76 -> Just Georgian
    77 -> Just Kongo
    78 -> Just KikuyuGikuyu
    79 -> Just KwanyamaKuanyama
    80 -> Just Kazakh
    81 -> Just KalaallisutGreenlandic
    82 -> Just Khmer
    83 -> Just Kannada
    84 -> Just Korean
    85 -> Just Kanuri
    86 -> Just Kashmiri
    87 -> Just Kurdish
    88 -> Just Komi
    89 -> Just Cornish
    90 -> Just Kyrgyz
    91 -> Just Latin
    92 -> Just LuxembourgishLetzeburgesch
    93 -> Just Ganda
    94 -> Just LimburgishLimburganLimburger
    95 -> Just Lingala
    96 -> Just Lao
    97 -> Just Lithuanian
    98 -> Just LubaKatanga
    99 -> Just Latvian
    100 -> Just Malagasy
    101 -> Just Marshallese
    102 -> Just Maori
    103 -> Just Macedonian
    104 -> Just Malayalam
    105 -> Just Mongolian
    106 -> Just MarathiMarathi
    107 -> Just Malay
    108 -> Just Maltese
    109 -> Just Burmese
    110 -> Just Nauruan
    111 -> Just NorwegianBokmal
    112 -> Just NorthernNdebele
    113 -> Just Nepali
    114 -> Just Ndonga
    115 -> Just Dutch
    116 -> Just NorwegianNynorsk
    117 -> Just Norwegian
    118 -> Just SouthernNdebele
    119 -> Just NavajoNavaho
    120 -> Just ChichewaChewaNyanja
    121 -> Just Occitan
    122 -> Just OjibweOjibwa
    123 -> Just Oromo
    124 -> Just Oriya
    125 -> Just OssetianOssetic
    126 -> Just EasternPunjabi
    127 -> Just Pali
    128 -> Just Polish
    129 -> Just PashtoPushto
    130 -> Just Portuguese
    131 -> Just Quechua
    132 -> Just Romansh
    133 -> Just Kirundi
    134 -> Just Romanian
    135 -> Just Russian
    136 -> Just Kinyarwanda
    137 -> Just SanskritSamskrta
    138 -> Just Sardinian
    139 -> Just Sindhi
    140 -> Just NorthernSami
    141 -> Just Sango
    142 -> Just SinhaleseSinhala
    143 -> Just Slovak
    144 -> Just Slovene
    145 -> Just Samoan
    146 -> Just Shona
    147 -> Just Somali
    148 -> Just Albanian
    149 -> Just Serbian
    150 -> Just Swati
    151 -> Just SouthernSotho
    152 -> Just Sundanese
    153 -> Just Swedish
    154 -> Just Swahili
    155 -> Just Tamil
    156 -> Just Telugu
    157 -> Just Tajik
    158 -> Just Thai
    159 -> Just Tigrinya
    160 -> Just Turkmen
    161 -> Just Tagalog
    162 -> Just Tswana
    163 -> Just TongaTongaIslands
    164 -> Just Turkish
    165 -> Just Tsonga
    166 -> Just Tatar
    167 -> Just Twi
    168 -> Just Tahitian
    169 -> Just Uyghur
    170 -> Just Ukrainian
    171 -> Just Urdu
    172 -> Just Uzbek
    173 -> Just Venda
    174 -> Just Vietnamese
    175 -> Just Volapuk
    176 -> Just Walloon
    177 -> Just Wolof
    178 -> Just Xhosa
    179 -> Just Yiddish
    180 -> Just Yoruba
    181 -> Just ZhuangChuang
    182 -> Just Chinese
    183 -> Just Zulu
    _ -> Nothing
  fromEnum = case _ of
    Afar -> 0
    Abkhaz -> 1
    Avestan -> 2
    Afrikaans -> 3
    Akan -> 4
    Amharic -> 5
    Aragonese -> 6
    Arabic -> 7
    Assamese -> 8
    Avaric -> 9
    Aymara -> 10
    Azerbaijani -> 11
    Bashkir -> 12
    Belarusian -> 13
    Bulgarian -> 14
    Bihari -> 15
    Bislama -> 16
    Bambara -> 17
    BengaliBangla -> 18
    TibetanStandardTibetanCentral -> 19
    Breton -> 20
    Bosnian -> 21
    Catalan -> 22
    Chechen -> 23
    Chamorro -> 24
    Corsican -> 25
    Cree -> 26
    Czech -> 27
    OldChurchSlavonicChurchSlavonicOldBulgarian -> 28
    Chuvash -> 29
    Welsh -> 30
    Danish -> 31
    German -> 32
    DivehiDhivehiMaldivian -> 33
    Dzongkha -> 34
    Ewe -> 35
    GreekModern -> 36
    English -> 37
    Esperanto -> 38
    Spanish -> 39
    Estonian -> 40
    Basque -> 41
    PersianFarsi -> 42
    FulaFulahPulaarPular -> 43
    Finnish -> 44
    Fijian -> 45
    Faroese -> 46
    French -> 47
    WesternFrisian -> 48
    Irish -> 49
    ScottishGaelicGaelic -> 50
    Galician -> 51
    Guarani -> 52
    Gujarati -> 53
    Manx -> 54
    Hausa -> 55
    HebrewModern -> 56
    Hindi -> 57
    HiriMotu -> 58
    Croatian -> 59
    HaitianHaitianCreole -> 60
    Hungarian -> 61
    Armenian -> 62
    Herero -> 63
    Interlingua -> 64
    Indonesian -> 65
    Interlingue -> 66
    Igbo -> 67
    Nuosu -> 68
    Inupiaq -> 69
    Ido -> 70
    Icelandic -> 71
    Italian -> 72
    Inuktitut -> 73
    Japanese -> 74
    Javanese -> 75
    Georgian -> 76
    Kongo -> 77
    KikuyuGikuyu -> 78
    KwanyamaKuanyama -> 79
    Kazakh -> 80
    KalaallisutGreenlandic -> 81
    Khmer -> 82
    Kannada -> 83
    Korean -> 84
    Kanuri -> 85
    Kashmiri -> 86
    Kurdish -> 87
    Komi -> 88
    Cornish -> 89
    Kyrgyz -> 90
    Latin -> 91
    LuxembourgishLetzeburgesch -> 92
    Ganda -> 93
    LimburgishLimburganLimburger -> 94
    Lingala -> 95
    Lao -> 96
    Lithuanian -> 97
    LubaKatanga -> 98
    Latvian -> 99
    Malagasy -> 100
    Marshallese -> 101
    Maori -> 102
    Macedonian -> 103
    Malayalam -> 104
    Mongolian -> 105
    MarathiMarathi -> 106
    Malay -> 107
    Maltese -> 108
    Burmese -> 109
    Nauruan -> 110
    NorwegianBokmal -> 111
    NorthernNdebele -> 112
    Nepali -> 113
    Ndonga -> 114
    Dutch -> 115
    NorwegianNynorsk -> 116
    Norwegian -> 117
    SouthernNdebele -> 118
    NavajoNavaho -> 119
    ChichewaChewaNyanja -> 120
    Occitan -> 121
    OjibweOjibwa -> 122
    Oromo -> 123
    Oriya -> 124
    OssetianOssetic -> 125
    EasternPunjabi -> 126
    Pali -> 127
    Polish -> 128
    PashtoPushto -> 129
    Portuguese -> 130
    Quechua -> 131
    Romansh -> 132
    Kirundi -> 133
    Romanian -> 134
    Russian -> 135
    Kinyarwanda -> 136
    SanskritSamskrta -> 137
    Sardinian -> 138
    Sindhi -> 139
    NorthernSami -> 140
    Sango -> 141
    SinhaleseSinhala -> 142
    Slovak -> 143
    Slovene -> 144
    Samoan -> 145
    Shona -> 146
    Somali -> 147
    Albanian -> 148
    Serbian -> 149
    Swati -> 150
    SouthernSotho -> 151
    Sundanese -> 152
    Swedish -> 153
    Swahili -> 154
    Tamil -> 155
    Telugu -> 156
    Tajik -> 157
    Thai -> 158
    Tigrinya -> 159
    Turkmen -> 160
    Tagalog -> 161
    Tswana -> 162
    TongaTongaIslands -> 163
    Turkish -> 164
    Tsonga -> 165
    Tatar -> 166
    Twi -> 167
    Tahitian -> 168
    Uyghur -> 169
    Ukrainian -> 170
    Urdu -> 171
    Uzbek -> 172
    Venda -> 173
    Vietnamese -> 174
    Volapuk -> 175
    Walloon -> 176
    Wolof -> 177
    Xhosa -> 178
    Yiddish -> 179
    Yoruba -> 180
    ZhuangChuang -> 181
    Chinese -> 182
    Zulu -> 183

toCode :: Language -> String
toCode = case _ of
  Afar -> "aa"
  Abkhaz -> "ab"
  Avestan -> "ae"
  Afrikaans -> "af"
  Akan -> "ak"
  Amharic -> "am"
  Aragonese -> "an"
  Arabic -> "ar"
  Assamese -> "as"
  Avaric -> "av"
  Aymara -> "ay"
  Azerbaijani -> "az"
  Bashkir -> "ba"
  Belarusian -> "be"
  Bulgarian -> "bg"
  Bihari -> "bh"
  Bislama -> "bi"
  Bambara -> "bm"
  BengaliBangla -> "bn"
  TibetanStandardTibetanCentral -> "bo"
  Breton -> "br"
  Bosnian -> "bs"
  Catalan -> "ca"
  Chechen -> "ce"
  Chamorro -> "ch"
  Corsican -> "co"
  Cree -> "cr"
  Czech -> "cs"
  OldChurchSlavonicChurchSlavonicOldBulgarian -> "cu"
  Chuvash -> "cv"
  Welsh -> "cy"
  Danish -> "da"
  German -> "de"
  DivehiDhivehiMaldivian -> "dv"
  Dzongkha -> "dz"
  Ewe -> "ee"
  GreekModern -> "el"
  English -> "en"
  Esperanto -> "eo"
  Spanish -> "es"
  Estonian -> "et"
  Basque -> "eu"
  PersianFarsi -> "fa"
  FulaFulahPulaarPular -> "ff"
  Finnish -> "fi"
  Fijian -> "fj"
  Faroese -> "fo"
  French -> "fr"
  WesternFrisian -> "fy"
  Irish -> "ga"
  ScottishGaelicGaelic -> "gd"
  Galician -> "gl"
  Guarani -> "gn"
  Gujarati -> "gu"
  Manx -> "gv"
  Hausa -> "ha"
  HebrewModern -> "he"
  Hindi -> "hi"
  HiriMotu -> "ho"
  Croatian -> "hr"
  HaitianHaitianCreole -> "ht"
  Hungarian -> "hu"
  Armenian -> "hy"
  Herero -> "hz"
  Interlingua -> "ia"
  Indonesian -> "id"
  Interlingue -> "ie"
  Igbo -> "ig"
  Nuosu -> "ii"
  Inupiaq -> "ik"
  Ido -> "io"
  Icelandic -> "is"
  Italian -> "it"
  Inuktitut -> "iu"
  Japanese -> "ja"
  Javanese -> "jv"
  Georgian -> "ka"
  Kongo -> "kg"
  KikuyuGikuyu -> "ki"
  KwanyamaKuanyama -> "kj"
  Kazakh -> "kk"
  KalaallisutGreenlandic -> "kl"
  Khmer -> "km"
  Kannada -> "kn"
  Korean -> "ko"
  Kanuri -> "kr"
  Kashmiri -> "ks"
  Kurdish -> "ku"
  Komi -> "kv"
  Cornish -> "kw"
  Kyrgyz -> "ky"
  Latin -> "la"
  LuxembourgishLetzeburgesch -> "lb"
  Ganda -> "lg"
  LimburgishLimburganLimburger -> "li"
  Lingala -> "ln"
  Lao -> "lo"
  Lithuanian -> "lt"
  LubaKatanga -> "lu"
  Latvian -> "lv"
  Malagasy -> "mg"
  Marshallese -> "mh"
  Maori -> "mi"
  Macedonian -> "mk"
  Malayalam -> "ml"
  Mongolian -> "mn"
  MarathiMarathi -> "mr"
  Malay -> "ms"
  Maltese -> "mt"
  Burmese -> "my"
  Nauruan -> "na"
  NorwegianBokmal -> "nb"
  NorthernNdebele -> "nd"
  Nepali -> "ne"
  Ndonga -> "ng"
  Dutch -> "nl"
  NorwegianNynorsk -> "nn"
  Norwegian -> "no"
  SouthernNdebele -> "nr"
  NavajoNavaho -> "nv"
  ChichewaChewaNyanja -> "ny"
  Occitan -> "oc"
  OjibweOjibwa -> "oj"
  Oromo -> "om"
  Oriya -> "or"
  OssetianOssetic -> "os"
  EasternPunjabi -> "pa"
  Pali -> "pi"
  Polish -> "pl"
  PashtoPushto -> "ps"
  Portuguese -> "pt"
  Quechua -> "qu"
  Romansh -> "rm"
  Kirundi -> "rn"
  Romanian -> "ro"
  Russian -> "ru"
  Kinyarwanda -> "rw"
  SanskritSamskrta -> "sa"
  Sardinian -> "sc"
  Sindhi -> "sd"
  NorthernSami -> "se"
  Sango -> "sg"
  SinhaleseSinhala -> "si"
  Slovak -> "sk"
  Slovene -> "sl"
  Samoan -> "sm"
  Shona -> "sn"
  Somali -> "so"
  Albanian -> "sq"
  Serbian -> "sr"
  Swati -> "ss"
  SouthernSotho -> "st"
  Sundanese -> "su"
  Swedish -> "sv"
  Swahili -> "sw"
  Tamil -> "ta"
  Telugu -> "te"
  Tajik -> "tg"
  Thai -> "th"
  Tigrinya -> "ti"
  Turkmen -> "tk"
  Tagalog -> "tl"
  Tswana -> "tn"
  TongaTongaIslands -> "to"
  Turkish -> "tr"
  Tsonga -> "ts"
  Tatar -> "tt"
  Twi -> "tw"
  Tahitian -> "ty"
  Uyghur -> "ug"
  Ukrainian -> "uk"
  Urdu -> "ur"
  Uzbek -> "uz"
  Venda -> "ve"
  Vietnamese -> "vi"
  Volapuk -> "vo"
  Walloon -> "wa"
  Wolof -> "wo"
  Xhosa -> "xh"
  Yiddish -> "yi"
  Yoruba -> "yo"
  ZhuangChuang -> "za"
  Chinese -> "zh"
  Zulu -> "zu"

fromCode :: String -> Maybe Language
fromCode = case _ of
  "aa" -> Just Afar
  "ab" -> Just Abkhaz
  "ae" -> Just Avestan
  "af" -> Just Afrikaans
  "ak" -> Just Akan
  "am" -> Just Amharic
  "an" -> Just Aragonese
  "ar" -> Just Arabic
  "as" -> Just Assamese
  "av" -> Just Avaric
  "ay" -> Just Aymara
  "az" -> Just Azerbaijani
  "ba" -> Just Bashkir
  "be" -> Just Belarusian
  "bg" -> Just Bulgarian
  "bh" -> Just Bihari
  "bi" -> Just Bislama
  "bm" -> Just Bambara
  "bn" -> Just BengaliBangla
  "bo" -> Just TibetanStandardTibetanCentral
  "br" -> Just Breton
  "bs" -> Just Bosnian
  "ca" -> Just Catalan
  "ce" -> Just Chechen
  "ch" -> Just Chamorro
  "co" -> Just Corsican
  "cr" -> Just Cree
  "cs" -> Just Czech
  "cu" -> Just OldChurchSlavonicChurchSlavonicOldBulgarian
  "cv" -> Just Chuvash
  "cy" -> Just Welsh
  "da" -> Just Danish
  "de" -> Just German
  "dv" -> Just DivehiDhivehiMaldivian
  "dz" -> Just Dzongkha
  "ee" -> Just Ewe
  "el" -> Just GreekModern
  "en" -> Just English
  "eo" -> Just Esperanto
  "es" -> Just Spanish
  "et" -> Just Estonian
  "eu" -> Just Basque
  "fa" -> Just PersianFarsi
  "ff" -> Just FulaFulahPulaarPular
  "fi" -> Just Finnish
  "fj" -> Just Fijian
  "fo" -> Just Faroese
  "fr" -> Just French
  "fy" -> Just WesternFrisian
  "ga" -> Just Irish
  "gd" -> Just ScottishGaelicGaelic
  "gl" -> Just Galician
  "gn" -> Just Guarani
  "gu" -> Just Gujarati
  "gv" -> Just Manx
  "ha" -> Just Hausa
  "he" -> Just HebrewModern
  "hi" -> Just Hindi
  "ho" -> Just HiriMotu
  "hr" -> Just Croatian
  "ht" -> Just HaitianHaitianCreole
  "hu" -> Just Hungarian
  "hy" -> Just Armenian
  "hz" -> Just Herero
  "ia" -> Just Interlingua
  "id" -> Just Indonesian
  "ie" -> Just Interlingue
  "ig" -> Just Igbo
  "ii" -> Just Nuosu
  "ik" -> Just Inupiaq
  "io" -> Just Ido
  "is" -> Just Icelandic
  "it" -> Just Italian
  "iu" -> Just Inuktitut
  "ja" -> Just Japanese
  "jv" -> Just Javanese
  "ka" -> Just Georgian
  "kg" -> Just Kongo
  "ki" -> Just KikuyuGikuyu
  "kj" -> Just KwanyamaKuanyama
  "kk" -> Just Kazakh
  "kl" -> Just KalaallisutGreenlandic
  "km" -> Just Khmer
  "kn" -> Just Kannada
  "ko" -> Just Korean
  "kr" -> Just Kanuri
  "ks" -> Just Kashmiri
  "ku" -> Just Kurdish
  "kv" -> Just Komi
  "kw" -> Just Cornish
  "ky" -> Just Kyrgyz
  "la" -> Just Latin
  "lb" -> Just LuxembourgishLetzeburgesch
  "lg" -> Just Ganda
  "li" -> Just LimburgishLimburganLimburger
  "ln" -> Just Lingala
  "lo" -> Just Lao
  "lt" -> Just Lithuanian
  "lu" -> Just LubaKatanga
  "lv" -> Just Latvian
  "mg" -> Just Malagasy
  "mh" -> Just Marshallese
  "mi" -> Just Maori
  "mk" -> Just Macedonian
  "ml" -> Just Malayalam
  "mn" -> Just Mongolian
  "mr" -> Just MarathiMarathi
  "ms" -> Just Malay
  "mt" -> Just Maltese
  "my" -> Just Burmese
  "na" -> Just Nauruan
  "nb" -> Just NorwegianBokmal
  "nd" -> Just NorthernNdebele
  "ne" -> Just Nepali
  "ng" -> Just Ndonga
  "nl" -> Just Dutch
  "nn" -> Just NorwegianNynorsk
  "no" -> Just Norwegian
  "nr" -> Just SouthernNdebele
  "nv" -> Just NavajoNavaho
  "ny" -> Just ChichewaChewaNyanja
  "oc" -> Just Occitan
  "oj" -> Just OjibweOjibwa
  "om" -> Just Oromo
  "or" -> Just Oriya
  "os" -> Just OssetianOssetic
  "pa" -> Just EasternPunjabi
  "pi" -> Just Pali
  "pl" -> Just Polish
  "ps" -> Just PashtoPushto
  "pt" -> Just Portuguese
  "qu" -> Just Quechua
  "rm" -> Just Romansh
  "rn" -> Just Kirundi
  "ro" -> Just Romanian
  "ru" -> Just Russian
  "rw" -> Just Kinyarwanda
  "sa" -> Just SanskritSamskrta
  "sc" -> Just Sardinian
  "sd" -> Just Sindhi
  "se" -> Just NorthernSami
  "sg" -> Just Sango
  "si" -> Just SinhaleseSinhala
  "sk" -> Just Slovak
  "sl" -> Just Slovene
  "sm" -> Just Samoan
  "sn" -> Just Shona
  "so" -> Just Somali
  "sq" -> Just Albanian
  "sr" -> Just Serbian
  "ss" -> Just Swati
  "st" -> Just SouthernSotho
  "su" -> Just Sundanese
  "sv" -> Just Swedish
  "sw" -> Just Swahili
  "ta" -> Just Tamil
  "te" -> Just Telugu
  "tg" -> Just Tajik
  "th" -> Just Thai
  "ti" -> Just Tigrinya
  "tk" -> Just Turkmen
  "tl" -> Just Tagalog
  "tn" -> Just Tswana
  "to" -> Just TongaTongaIslands
  "tr" -> Just Turkish
  "ts" -> Just Tsonga
  "tt" -> Just Tatar
  "tw" -> Just Twi
  "ty" -> Just Tahitian
  "ug" -> Just Uyghur
  "uk" -> Just Ukrainian
  "ur" -> Just Urdu
  "uz" -> Just Uzbek
  "ve" -> Just Venda
  "vi" -> Just Vietnamese
  "vo" -> Just Volapuk
  "wa" -> Just Walloon
  "wo" -> Just Wolof
  "xh" -> Just Xhosa
  "yi" -> Just Yiddish
  "yo" -> Just Yoruba
  "za" -> Just ZhuangChuang
  "zh" -> Just Chinese
  "zu" -> Just Zulu
  _ -> Nothing

allLanguages :: Array Language
allLanguages = enumFromTo bottom top

instance WriteForeign Language where
  writeImpl = toCode >>> writeImpl

instance ReadForeign Language where
  readImpl f = do
    let parse s = case fromCode s of
          Just l -> pure l
          Nothing -> throwError $ pure $ ForeignError $ "Unknown language: " <> s
    s <- readImpl f
    parse s

