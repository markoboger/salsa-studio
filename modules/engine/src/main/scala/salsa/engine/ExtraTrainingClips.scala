package salsa.engine

/** Metadata of one clip of the extra PromptHMR training batches (Dance Dojo On1, further Library of Dance clips),
  * from the clip manifests on ORICO (clips/dance_dojo_on1/manifest.json, clips/library_of_dance_more/manifest.json).
  * A clip becomes a menu entry only once its PromptHMR GLB is listed in /mocap/training_prompthmr/index.json.
  */
final case class ExtraClipMeta(
    id: String,
    videoId: String,
    author: String,
    index: Int,
    stem: String,
    label: String,
    category: Option[String],
    videoDurationSeconds: Double
)

object ExtraTrainingClips:
  val DanceDojo: String      = "Dance Dojo"
  val LibraryOfDance: String = YoutubeTrainingClips.LibraryOfDance

  val DanceDojoPrefix: String      = "yt:dance_dojo_on1:"
  val LibraryOfDancePrefix: String = "yt:library_of_dance_more:"

  /** True for clip ids of the extra batches, which only have a PromptHMR GLB (no GVHMR GLB). */
  def isExtraClipId(id: String): Boolean =
    id != null && (id.startsWith(DanceDojoPrefix) || id.startsWith(LibraryOfDancePrefix))

  val Catalog: Vector[ExtraClipMeta] = Vector(
    ExtraClipMeta("yt:dance_dojo_on1:01", "FjuphdzCM48", DanceDojo, 1, "01_FjuphdzCM48_Basic_Salsa_Steps_for_Beginners_On1_Side", "Basic Salsa Steps for Beginners On1 - Side Basic & Front-Back Basic", Some("Beginner Salsa Moves On1"), 38.0),
    ExtraClipMeta("yt:dance_dojo_on1:02", "i0rQ3YlkgDw", DanceDojo, 2, "02_i0rQ3YlkgDw_Salsa_Dancing_Basic_Steps_for_Beginners_", "Salsa Dancing Basic Steps for Beginners On1 - Back Basic & Cumbia Basic", Some("Beginner Salsa Moves On1"), 72.0),
    ExtraClipMeta("yt:dance_dojo_on1:03", "zYRoj4Dj4dk", DanceDojo, 3, "03_zYRoj4Dj4dk_Salsa_Turns_and_Spins_for_Beginners_On1_", "Salsa Turns and Spins for Beginners On1 - 5 Basic Right Turns", Some("Beginner Salsa Moves On1"), 52.0),
    ExtraClipMeta("yt:dance_dojo_on1:04", "JL5XnGt8Bj0", DanceDojo, 4, "04_JL5XnGt8Bj0_Salsa_Cross_Body_Lead_On1_Beginner_Salsa", "Salsa Cross Body Lead On1 - Beginner Salsa Steps for Couples", Some("Beginner Salsa Moves On1"), 39.0),
    ExtraClipMeta("yt:dance_dojo_on1:05", "SnYQFo9Huy0", DanceDojo, 5, "05_SnYQFo9Huy0_Salsa_Change_of_Place_Beginner_Salsa_Mov", "Salsa Change of Place - Beginner Salsa Moves On1", Some("Beginner Salsa Moves On1"), 36.0),
    ExtraClipMeta("yt:dance_dojo_on1:06", "dGtw4x6trJk", DanceDojo, 6, "06_dGtw4x6trJk_Salsa_Basic_Turns_On1_5_Right_Turns_with", "Salsa Basic Turns On1 - 5 Right Turns (with back breaks)", Some("Beginner Salsa Moves On1"), 53.0),
    ExtraClipMeta("yt:dance_dojo_on1:07", "aq-t2JOHpHw", DanceDojo, 7, "07_aq-t2JOHpHw_Salsa_Left_Turn_with_Checks_Basic_Salsa_", "Salsa Left Turn with Checks - Basic Salsa Turns On1", Some("Beginner Salsa Moves On1"), 49.0),
    ExtraClipMeta("yt:dance_dojo_on1:08", "Wc07a0ufac8", DanceDojo, 8, "08_Wc07a0ufac8_Basic_Salsa_Moves_On1_Shoulder_Catches_T", "Basic Salsa Moves On1: Shoulder Catches", Some("Beginner Salsa Moves On1"), 44.0),
    ExtraClipMeta("yt:dance_dojo_on1:09", "XZNjmBuprAI", DanceDojo, 9, "09_XZNjmBuprAI_Basic_Salsa_Moves_On1_Continuous_Shoulde", "Basic Salsa Moves On1: Continuous Shoulder Catches", Some("Beginner Salsa Moves On1"), 42.0),
    ExtraClipMeta("yt:dance_dojo_on1:10", "Fy9b2rN6zV8", DanceDojo, 10, "10_Fy9b2rN6zV8_Basic_Salsa_Steps_For_Men_Ochos_On1_TheD", "Basic Salsa Steps For Men: Ochos On1", Some("Beginner Salsa Moves On1"), 35.0),
    ExtraClipMeta("yt:dance_dojo_on1:11", "LJn43K9e9kM", DanceDojo, 11, "11_LJn43K9e9kM_Basic_Salsa_Steps_For_Men_Cascading_Ocho", "Basic Salsa Steps For Men: Cascading Ochos On1", Some("Beginner Salsa Moves On1"), 36.0),
    ExtraClipMeta("yt:dance_dojo_on1:12", "2YGQOeyBxOg", DanceDojo, 12, "12_2YGQOeyBxOg_Beginner_Salsa_Steps_Hand_Switch_Ochos_O", "Beginner Salsa Steps: Hand Switch Ochos On1", Some("Beginner Salsa Moves On1"), 47.0),
    ExtraClipMeta("yt:dance_dojo_on1:13", "SR837R01Hmw", DanceDojo, 13, "13_SR837R01Hmw_Beginner_Salsa_Moves_for_Couples_New_Yor", "Beginner Salsa Moves for Couples: New York Walk On1", Some("Beginner Salsa Moves On1"), 28.0),
    ExtraClipMeta("yt:dance_dojo_on1:14", "kElTQEXtUqo", DanceDojo, 14, "14_kElTQEXtUqo_Beginner_Salsa_Turns_and_Spins_Inside_Tu", "Beginner Salsa Turns and Spins: Inside Turn On1", Some("Beginner Salsa Moves On1"), 30.0),
    ExtraClipMeta("yt:dance_dojo_on1:15", "K2pkwiNeadg", DanceDojo, 15, "15_K2pkwiNeadg_Salsa_Turns_and_Spins_for_Beginners_Insi", "Salsa Turns and Spins for Beginners: Inside Shoulder Turn On1", Some("Beginner Salsa Moves On1"), 39.0),
    ExtraClipMeta("yt:dance_dojo_on1:16", "ibARkYMJvzs", DanceDojo, 16, "16_ibARkYMJvzs_Salsa_Turns_and_Spins_for_Beginners_Outs", "Salsa Turns and Spins for Beginners: Outside Turn On1", Some("Beginner Salsa Moves On1"), 26.0),
    ExtraClipMeta("yt:dance_dojo_on1:17", "P7glB9ckt9E", DanceDojo, 17, "17_P7glB9ckt9E_Beginner_Salsa_Moves_Reverse_Cross_Body_", "Beginner Salsa Moves: Reverse Cross Body Lead On1", Some("Beginner Salsa Moves On1"), 34.0),
    ExtraClipMeta("yt:dance_dojo_on1:18", "E5g6m_bc6lA", DanceDojo, 18, "18_E5g6m_bc6lA_Beginner_Salsa_Moves_for_Men_The_Suave_O", "Beginner Salsa Moves for Men: The Suave On1", Some("Beginner Salsa Moves On1"), 33.0),
    ExtraClipMeta("yt:dance_dojo_on1:19", "ckgu-EXCn1w", DanceDojo, 19, "19_ckgu-EXCn1w_Beginner_Salsa_Steps_for_Men_The_Rejecti", "Beginner Salsa Steps for Men: The Rejection On1", Some("Beginner Salsa Moves On1"), 35.0),
    ExtraClipMeta("yt:dance_dojo_on1:20", "mM2Tp2xHWl0", DanceDojo, 20, "20_mM2Tp2xHWl0_Hesitation_Beginner_Salsa_Moves_On1_TheD", "Hesitation - Beginner Salsa Moves On1", Some("Beginner Salsa Moves On1"), 42.0),
    ExtraClipMeta("yt:dance_dojo_on1:21", "dsK50wpfaNA", DanceDojo, 21, "21_dsK50wpfaNA_Salsa_Basics_Cross_Body_Leads_Beginner_S", "Salsa Basics & Cross Body Leads - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 45.0),
    ExtraClipMeta("yt:dance_dojo_on1:22", "XP6dc30yEf8", DanceDojo, 22, "22_XP6dc30yEf8_Right_Turns_with_Cross_Body_Leads_Beginn", "Right Turns with Cross Body Leads - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 58.0),
    ExtraClipMeta("yt:dance_dojo_on1:23", "g9S7cX-tJs8", DanceDojo, 23, "23_g9S7cX-tJs8_Change_of_Place_Cross_Body_Lead_Beginner", "Change of Place & Cross Body Lead - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 34.0),
    ExtraClipMeta("yt:dance_dojo_on1:24", "TLGYsFSol1o", DanceDojo, 24, "24_TLGYsFSol1o_Pass_Right_and_Turn_Beginner_Salsa_Patte", "Pass Right and Turn - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 49.0),
    ExtraClipMeta("yt:dance_dojo_on1:25", "ZvfaGouKXJU", DanceDojo, 25, "25_ZvfaGouKXJU_Everyone_to_the_Right_Beginner_Salsa_Pat", "Everyone to the Right - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 53.0),
    ExtraClipMeta("yt:dance_dojo_on1:26", "19pVq3xO29U", DanceDojo, 26, "26_19pVq3xO29U_Hammerlock_Unwind_Beginner_Salsa_Pattern", "Hammerlock Unwind - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 44.0),
    ExtraClipMeta("yt:dance_dojo_on1:27", "jknGmCobbiE", DanceDojo, 27, "27_jknGmCobbiE_The_Loopy_Waiter_Beginner_Salsa_Patterns", "The Loopy Waiter - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 42.0),
    ExtraClipMeta("yt:dance_dojo_on1:28", "MX5EOAAcbWc", DanceDojo, 28, "28_MX5EOAAcbWc_Siesta_Swoop_Beginner_Salsa_Patterns_On1", "Siesta Swoop - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 39.0),
    ExtraClipMeta("yt:dance_dojo_on1:29", "iyzBsJlqKbA", DanceDojo, 29, "29_iyzBsJlqKbA_Handshake_Beginner_Salsa_Patterns_On1_Th", "Handshake - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 46.0),
    ExtraClipMeta("yt:dance_dojo_on1:30", "SDty8htpSgU", DanceDojo, 30, "30_SDty8htpSgU_Around_the_World_Beginner_Salsa_Patterns", "Around the World - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 42.0),
    ExtraClipMeta("yt:dance_dojo_on1:31", "RCQ6336BFQ8", DanceDojo, 31, "31_RCQ6336BFQ8_Red_Light_Green_Light_Beginner_Salsa_Pat", "Red Light Green Light - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 38.0),
    ExtraClipMeta("yt:dance_dojo_on1:32", "WPr30S-frpw", DanceDojo, 32, "32_WPr30S-frpw_Rolling_Barrel_Beginner_Salsa_Patterns_O", "Rolling Barrel - Beginner Salsa Patterns On1", Some("Beginner Salsa Patterns On1"), 44.0),
    ExtraClipMeta("yt:dance_dojo_on1:33", "5LFIZXbi_A4", DanceDojo, 33, "33_5LFIZXbi_A4_Change_the_Locks_Beginner_Salsa_Combo_On", "Change the Locks - Beginner Salsa Combo On 1", Some("Beginner Salsa Patterns On1"), 50.0),
    ExtraClipMeta("yt:dance_dojo_on1:34", "Buw6rFwQ5i8", DanceDojo, 34, "34_Buw6rFwQ5i8_Cross_Body_Open_Intermediate_Salsa_Steps", "Cross Body Open - Intermediate Salsa Steps On1", Some("Intermediate Salsa Moves On1"), 51.0),
    ExtraClipMeta("yt:dance_dojo_on1:35", "R5ay-z7sKnk", DanceDojo, 35, "35_R5ay-z7sKnk_Arm_Spiral_Intermediate_Salsa_Moves_On1_", "Arm Spiral - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 39.0),
    ExtraClipMeta("yt:dance_dojo_on1:36", "-zL_EMT_IqA", DanceDojo, 36, "36_-zL_EMT_IqA_Pull_Through_Intermediate_Salsa_Moves_On", "Pull Through - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 35.0),
    ExtraClipMeta("yt:dance_dojo_on1:37", "0UDKVB4KfU8", DanceDojo, 37, "37_0UDKVB4KfU8_Tow_Truck_Intermediate_Salsa_Moves_On1_T", "Tow Truck - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 39.0),
    ExtraClipMeta("yt:dance_dojo_on1:38", "-txjjF3C9N0", DanceDojo, 38, "38_-txjjF3C9N0_Free_Spin_Intermediate_Salsa_Moves_On1_T", "Free Spin - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 40.0),
    ExtraClipMeta("yt:dance_dojo_on1:39", "NwE1VHdH310", DanceDojo, 39, "39_NwE1VHdH310_The_Wrap_Intermediate_Salsa_Moves_On1_Th", "The Wrap - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 41.0),
    ExtraClipMeta("yt:dance_dojo_on1:40", "mvW_Un0TenQ", DanceDojo, 40, "40_mvW_Un0TenQ_Semi_Circle_Intermediate_Salsa_Moves_On1", "Semi Circle - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 30.0),
    ExtraClipMeta("yt:dance_dojo_on1:41", "8TQ__-u6Wjg", DanceDojo, 41, "41_8TQ__-u6Wjg_Reverse_Outside_Turn_Intermediate_Salsa_", "Reverse Outside Turn - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 36.0),
    ExtraClipMeta("yt:dance_dojo_on1:42", "lvDOgM1uLa0", DanceDojo, 42, "42_lvDOgM1uLa0_Traveling_Turns_Intermediate_Salsa_Moves", "Traveling Turns - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 36.0),
    ExtraClipMeta("yt:dance_dojo_on1:43", "AqKRFFRAQJs", DanceDojo, 43, "43_AqKRFFRAQJs_Back_Spot_Turn_Intermediate_Salsa_Moves_", "Back Spot Turn - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 37.0),
    ExtraClipMeta("yt:dance_dojo_on1:44", "5LPY3UBN6z4", DanceDojo, 44, "44_5LPY3UBN6z4_Multiple_Back_Spot_Turn_Intermediate_Sal", "Multiple Back Spot Turn - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 44.0),
    ExtraClipMeta("yt:dance_dojo_on1:45", "dJysEWMTsco", DanceDojo, 45, "45_dJysEWMTsco_Copa_Intermediate_Salsa_Moves_On1_TheDan", "Copa - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 39.0),
    ExtraClipMeta("yt:dance_dojo_on1:46", "jUGR_3dFUqU", DanceDojo, 46, "46_jUGR_3dFUqU_The_Cape_Intermediate_Salsa_Moves_On1_Th", "The Cape - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 43.0),
    ExtraClipMeta("yt:dance_dojo_on1:47", "iZpn51dq1GE", DanceDojo, 47, "47_iZpn51dq1GE_Barrel_Roll_Intermediate_Salsa_Moves_On1", "Barrel Roll - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 37.0),
    ExtraClipMeta("yt:dance_dojo_on1:48", "FGgtQQJM7Ro", DanceDojo, 48, "48_FGgtQQJM7Ro_Walk_Around_Intermediate_Salsa_Moves_On1", "Walk Around - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 38.0),
    ExtraClipMeta("yt:dance_dojo_on1:49", "SahNslF9CzQ", DanceDojo, 49, "49_SahNslF9CzQ_360_Turn_Intermediate_Salsa_Moves_On1_Th", "360 Turn - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 32.0),
    ExtraClipMeta("yt:dance_dojo_on1:50", "ljyPXoYeRas", DanceDojo, 50, "50_ljyPXoYeRas_Double_Turn_Salsa_Turns_and_Spins_On1_Th", "Double Turn - Salsa Turns and Spins On1", Some("Intermediate Salsa Moves On1"), 39.0),
    ExtraClipMeta("yt:dance_dojo_on1:51", "D9zkRJvLgRI", DanceDojo, 51, "51_D9zkRJvLgRI_Swing_Step_with_a_Partner_Intermediate_S", "Swing Step with a Partner - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 40.0),
    ExtraClipMeta("yt:dance_dojo_on1:52", "f8jNJO5mr4c", DanceDojo, 52, "52_f8jNJO5mr4c_Reverse_Inside_Turn_Intermediate_Salsa_M", "Reverse Inside Turn - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 33.0),
    ExtraClipMeta("yt:dance_dojo_on1:53", "jQM7xr3wvBI", DanceDojo, 53, "53_jQM7xr3wvBI_Diva_Walks_Intermediate_Salsa_Moves_On1_", "Diva Walks - Intermediate Salsa Moves On1", Some("Intermediate Salsa Moves On1"), 38.0),
    ExtraClipMeta("yt:dance_dojo_on1:54", "FSF-M6-GrP0", DanceDojo, 54, "54_FSF-M6-GrP0_Backhand_Pass_On1_Salsa_Dance_Turns_and_", "Backhand Pass On1 - Salsa Dance Turns and Spins", Some("Intermediate Salsa Moves On1"), 33.0),
    ExtraClipMeta("yt:dance_dojo_on1:55", "PCVu9IzaD14", DanceDojo, 55, "55_PCVu9IzaD14_El_Arco_Intermediate_Salsa_Patterns_On1_", "El Arco - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 50.0),
    ExtraClipMeta("yt:dance_dojo_on1:56", "frXkPnaHlMo", DanceDojo, 56, "56_frXkPnaHlMo_Mariposa_Intermediate_Salsa_Patterns_On1", "Mariposa - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 63.0),
    ExtraClipMeta("yt:dance_dojo_on1:57", "_p817wTMbKg", DanceDojo, 57, "57__p817wTMbKg_El_Matador_Intermediate_Salsa_Patterns_O", "El Matador - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 59.0),
    ExtraClipMeta("yt:dance_dojo_on1:58", "Wld_-pIPm5A", DanceDojo, 58, "58_Wld_-pIPm5A_Hammerlockin_Double_Crossin_Intermediate", "Hammerlockin' Double Crossin' - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 76.0),
    ExtraClipMeta("yt:dance_dojo_on1:59", "f7PfdMRmZJI", DanceDojo, 59, "59_f7PfdMRmZJI_Spanish_Butterfly_Intermediate_Salsa_Pat", "Spanish Butterfly - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 46.0),
    ExtraClipMeta("yt:dance_dojo_on1:60", "HTCqG4xEnV8", DanceDojo, 60, "60_HTCqG4xEnV8_Toss_and_Catch_Intermediate_Salsa_Patter", "Toss and Catch - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 45.0),
    ExtraClipMeta("yt:dance_dojo_on1:61", "HX9dARdBOf0", DanceDojo, 61, "61_HX9dARdBOf0_Walk_and_Roll_Intermediate_Salsa_Pattern", "Walk and Roll - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 48.0),
    ExtraClipMeta("yt:dance_dojo_on1:62", "SCm71o0sgUY", DanceDojo, 62, "62_SCm71o0sgUY_The_Spiral_Strut_Intermediate_Salsa_Patt", "The Spiral Strut - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 50.0),
    ExtraClipMeta("yt:dance_dojo_on1:63", "wTKqTF6ht5c", DanceDojo, 63, "63_wTKqTF6ht5c_Hesitation_Turn_Intermediate_Salsa_Patte", "Hesitation Turn - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 52.0),
    ExtraClipMeta("yt:dance_dojo_on1:64", "I09d5pRrW9Q", DanceDojo, 64, "64_I09d5pRrW9Q_Criss_Cross_Cuddle_Intermediate_Salsa_Pa", "Criss Cross Cuddle - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 44.0),
    ExtraClipMeta("yt:dance_dojo_on1:65", "8rMDJiyZ7Jk", DanceDojo, 65, "65_8rMDJiyZ7Jk_Inside_Out_Intermediate_Salsa_Patterns_O", "Inside Out - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 47.0),
    ExtraClipMeta("yt:dance_dojo_on1:66", "ohCoXOdsZkg", DanceDojo, 66, "66_ohCoXOdsZkg_Jimmy_Juggles_Intermediate_Salsa_Pattern", "Jimmy Juggles - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 54.0),
    ExtraClipMeta("yt:dance_dojo_on1:67", "adY8HGRSxqE", DanceDojo, 67, "67_adY8HGRSxqE_Se_or_Suave_Intermediate_Salsa_Patterns_", "Señor Suave - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 43.0),
    ExtraClipMeta("yt:dance_dojo_on1:68", "uBlyD-84A9U", DanceDojo, 68, "68_uBlyD-84A9U_Handcuffs_Intermediate_Salsa_Patterns_On", "Handcuffs - Intermediate Salsa Patterns On1", Some("Intermediate Salsa Patterns On1"), 50.0),
    ExtraClipMeta("yt:dance_dojo_on1:69", "Vx2mPRyAIXs", DanceDojo, 69, "69_Vx2mPRyAIXs_Libera_la_Mariposa_Intermediate_Salsa_Co", "Libera la Mariposa - Intermediate Salsa Combinations On1", Some("Intermediate Salsa Patterns On1"), 48.0),
    ExtraClipMeta("yt:dance_dojo_on1:70", "ldT8ITidZe0", DanceDojo, 70, "70_ldT8ITidZe0_Inside_Job_Intermediate_Salsa_Turn_Patte", "Inside Job - Intermediate Salsa Turn Patterns On1", Some("Intermediate Salsa Patterns On1"), 41.0),
    ExtraClipMeta("yt:dance_dojo_on1:71", "hCxbDVKqHmg", DanceDojo, 71, "71_hCxbDVKqHmg_Crazy_Hands_On_1_Salsa_Pattern_to_Train_", "Crazy Hands On 1 - Salsa Pattern to Train Fast Armwork (Beginner to Advanced)", Some("Intermediate Salsa Patterns On1"), 159.0),
    ExtraClipMeta("yt:dance_dojo_on1:72", "kIF7ty8rRGc", DanceDojo, 72, "72_kIF7ty8rRGc_Bouncy_Hands_Advanced_Salsa_Patterns_On1", "Bouncy Hands - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 38.0),
    ExtraClipMeta("yt:dance_dojo_on1:73", "kioQYZhc8s0", DanceDojo, 73, "73_kioQYZhc8s0_Not_Just_a_Fling_Advanced_Salsa_Patterns", "Not Just a Fling - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 50.0),
    ExtraClipMeta("yt:dance_dojo_on1:74", "fCOdRHBBLMs", DanceDojo, 74, "74_fCOdRHBBLMs_Sneaky_Hands_Advanced_Salsa_Patterns_On1", "Sneaky Hands - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 51.0),
    ExtraClipMeta("yt:dance_dojo_on1:75", "2DBjyGxzkt4", DanceDojo, 75, "75_2DBjyGxzkt4_The_Vortex_Advanced_Salsa_Patterns_On1_T", "The Vortex - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 45.0),
    ExtraClipMeta("yt:dance_dojo_on1:76", "X56lf7odWHs", DanceDojo, 76, "76_X56lf7odWHs_Behind_the_Back_Advanced_Salsa_Patterns_", "Behind the Back - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 64.0),
    ExtraClipMeta("yt:dance_dojo_on1:77", "Zrk43uOFqu4", DanceDojo, 77, "77_Zrk43uOFqu4_Buena_Onda_Advanced_Salsa_Patterns_On1_T", "Buena Onda - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 56.0),
    ExtraClipMeta("yt:dance_dojo_on1:78", "PYauuQpVtV8", DanceDojo, 78, "78_PYauuQpVtV8_Three_Six_Twist_Advanced_Salsa_Patterns_", "Three Six Twist - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 47.0),
    ExtraClipMeta("yt:dance_dojo_on1:79", "7h2j-bIkBo8", DanceDojo, 79, "79_7h2j-bIkBo8_Carrusel_Advanced_Salsa_Patterns_On1_The", "Carrusel - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 58.0),
    ExtraClipMeta("yt:dance_dojo_on1:80", "BHrFk2gQ2A4", DanceDojo, 80, "80_BHrFk2gQ2A4_Around_the_Way_On1_Advanced_Salsa_Patter", "Around the Way On1 - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 44.0),
    ExtraClipMeta("yt:dance_dojo_on1:81", "hvOYSBqX7EQ", DanceDojo, 81, "81_hvOYSBqX7EQ_The_Illusionist_Advanced_Salsa_Patterns_", "The Illusionist - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 44.0),
    ExtraClipMeta("yt:dance_dojo_on1:82", "6XTUiABh4-c", DanceDojo, 82, "82_6XTUiABh4-c_Twister_Advanced_Salsa_Patterns_On1_TheD", "Twister - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 53.0),
    ExtraClipMeta("yt:dance_dojo_on1:83", "edrTX6LlHCM", DanceDojo, 83, "83_edrTX6LlHCM_Double_Double_Advanced_Salsa_Patterns_On", "Double Double - Advanced Salsa Patterns On1", Some("Advanced Salsa Patterns On1"), 56.0),
    ExtraClipMeta("yt:dance_dojo_on1:84", "cl_rk9ALlGw", DanceDojo, 84, "84_cl_rk9ALlGw_Triple_Trouble_Advanced_Salsa_Combinatio", "Triple Trouble - Advanced Salsa Combinations On 1", Some("Advanced Salsa Patterns On1"), 61.0),
    ExtraClipMeta("yt:dance_dojo_on1:85", "XDt6GHHI0R8", DanceDojo, 85, "85_XDt6GHHI0R8_Advanced_Salsa_Pattern_On_1_You_Then_Me_", "Advanced Salsa Pattern On 1 - You Then Me (Test Your Technique!)", Some("Advanced Salsa Patterns On1"), 56.0),
    ExtraClipMeta("yt:library_of_dance_more:ats", "CdFjMsO-W1Y", LibraryOfDance, 1, "salsa_ats_Arch_Turn_Free_Spin", "Arch Turn Free Spin", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:chc", "eNWADMW9Wao", LibraryOfDance, 2, "salsa_chc_Crossed_Hand_Matador_Cross_Body_Lead", "Crossed-Hand Matador, Cross-Body Lead", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:tin", "NDDjJjTXjLM", LibraryOfDance, 3, "salsa_tin_Triple_Inside_Turn", "Triple Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dcp", "8JymnJUNy7c", LibraryOfDance, 4, "salsa_dcp_Double_Rainbow_Copa", "Double Rainbow Copa", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:wim", "lQ-CIfbaoYo", LibraryOfDance, 5, "salsa_wim_Sweetheart_Windows_Mixmaster_Combo", "Sweetheart, Windows, Mixmaster Combo", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:nrd", "cfG3AkvhLZ0", LibraryOfDance, 6, "salsa_nrd_Sombrero_Neck_Roll_Dip", "Sombrero Neck Roll Dip", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:drs", "_4M_ftGJBaQ", LibraryOfDance, 7, "salsa_drs_Dishrag_Sunburst", "Dishrag Sunburst", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cst", "wdEC-Cjp0xU", LibraryOfDance, 8, "salsa_cst_Chained_Spot_Turns", "Chained Spot Turns", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:csa", "VneNyd9Mmhw", LibraryOfDance, 9, "salsa_csa_Chained_Spot_Turns_Arch_Turn_Free_Spin", "Chained Spot Turns, Arch Turn Free Spin", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:hgs", "Y5az7Q8TtT8", LibraryOfDance, 10, "salsa_hgs_He_Goes_She_Goes", "He Goes, She Goes", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dst", "NOr9Yatlx5A", LibraryOfDance, 11, "salsa_dst_Double_Spot_Turn", "Double Spot Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dit", "4feWK-zvq7s", LibraryOfDance, 12, "salsa_dit_Double_Inside_Turn", "Double Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:sot", "3ZDF1hSXyrw", LibraryOfDance, 13, "salsa_sot_Outside_Turn", "Outside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dot", "GnUzLLkGaLE", LibraryOfDance, 14, "salsa_dot_Double_Outside_Turn", "Double Outside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dsd", "EB-IMgYhfy0", LibraryOfDance, 15, "salsa_dsd_Dishrag_Sunburst_Down_the_Tracks", "Dishrag Sunburst Down the Tracks", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:ddr", "7tcPNs62EpI", LibraryOfDance, 16, "salsa_ddr_Double_Dishrag_Down_the_Tracks", "Double Dishrag Down the Tracks", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:brt", "22YjTORvWtQ", LibraryOfDance, 17, "salsa_brt_Braced_R_to_R_Outside_Turn", "Braced R-to-R Outside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:brs", "yXyqGk45Msw", LibraryOfDance, 18, "salsa_brs_Braced_R_to_R_Free_Spin", "Braced R-to-R Free Spin", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:brr", "8x0mdNzKBkw", LibraryOfDance, 19, "salsa_brr_Braced_R_to_R_Rollaway", "Braced R-to-R Rollaway", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:brc", "wUvttnSZbCk", LibraryOfDance, 20, "salsa_brc_Braced_R_to_R_Turn_Combo", "Braced R-to-R Turn Combo", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:shc", "xX_Fi_vWP0g", LibraryOfDance, 21, "salsa_shc_Shoulder_Catch", "Shoulder Catch", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:shd", "UcG-MYeQO14", LibraryOfDance, 22, "salsa_shd_Shoulder_Catch_Double_Inside_Turn", "Shoulder Catch, Double Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cbr", "bDKevdkVF8s", LibraryOfDance, 23, "salsa_cbr_Repeated_Cross_Body_Lead", "Repeated Cross-Body Lead", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cbt", "NhvRy1vjEqU", LibraryOfDance, 24, "salsa_cbt_Cross_Body_Lead_Spot_Turn", "Cross-Body Lead, Spot Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cbb", "chWQxt0JXA0", LibraryOfDance, 25, "salsa_cbb_Cross_Body_Lead_Crossover_Break_Spot_Tur", "Cross-Body Lead, Crossover Break, Spot Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cbi", "ISHWD8zHJBE", LibraryOfDance, 26, "salsa_cbi_Cross_Body_Inside_Turn", "Cross-Body Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:ghs", "eu9rLuVY0AI", LibraryOfDance, 27, "salsa_ghs_Goofy_Hand_Free_Spin", "Goofy Hand Free Spin", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dcb", "GOq_-GK1yEk", LibraryOfDance, 28, "salsa_dcb_Dishrag_Cross_Body_Inside_Turn", "Dishrag, Cross-Body Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:chs", "bXJRzzVHtiE", LibraryOfDance, 29, "salsa_chs_Cross_Body_Dishrag_He_Goes_She_Goes", "Cross-Body Dishrag, He Goes, She Goes", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dci", "mQde7kVJX0Y", LibraryOfDance, 30, "salsa_dci_Double_Cross_Body_Inside_Turn", "Double Cross-Body Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cbc", "Gf4viUzv9Gc", LibraryOfDance, 31, "salsa_cbc_Cross_Body_Lead_to_Cradle_Double_Outside", "Cross-Body Lead to Cradle, Double Outside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:yoy", "8h4gjDqiE4Q", LibraryOfDance, 32, "salsa_yoy_Yo_Yo_to_Cradle_with_Deney_Terrio_Exit", "Yo Yo to Cradle with Deney Terrio Exit", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cbx", "MoIGK_Iyx6M", LibraryOfDance, 33, "salsa_cbx_Cross_Body_Lead_Texas_Tommy", "Cross-Body Lead, Texas Tommy", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:atp", "jqYDqTzqo6Y", LibraryOfDance, 34, "salsa_atp_Arch_Turn_Side_Pass", "Arch Turn Side Pass", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:atc", "rrHo-Qt98Ls", LibraryOfDance, 35, "salsa_atc_Arch_Turn_to_Cradle_Double_Outside_Turn", "Arch Turn to Cradle, Double Outside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:ath", "wywUOCm_xVE", LibraryOfDance, 36, "salsa_ath_with_High_Low_Exit", "with High Low Exit", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:atd", "tk8oVbjJ9Cs", LibraryOfDance, 37, "salsa_atd_with_Deney_Terrio_Exit", "with Deney Terrio Exit", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:crd", "IGP0lQNr608", LibraryOfDance, 38, "salsa_crd_Cradle_Bounce", "Cradle Bounce", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:ldl", "2pHsqrjilxs", LibraryOfDance, 39, "salsa_ldl_Loop_de_Loops_Chained_Inside_Turns", "Loop-de-Loops (Chained Inside Turns)", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:mdi", "3G4d8kyiFdw", LibraryOfDance, 40, "salsa_mdi_Matador_Double_Inside_Turn", "Matador, Double Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:som", "SXzHy88mCFQ", LibraryOfDance, 41, "salsa_som_Sombrero", "Sombrero", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:chm", "a9cOoVqJfHA", LibraryOfDance, 42, "salsa_chm_Crossed_Hand_Matador", "Crossed-Hand Matador", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cho", "zkwbSFUVFII", LibraryOfDance, 43, "salsa_cho_L_over_R_Cross_Body_Inside_Turn", "L-over-R Cross-Body Inside Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cha", "lXeSdbThLfI", LibraryOfDance, 44, "salsa_cha_L_over_R_Cross_Body_Inside_Turn_Arch_Tur", "L-over-R Cross-Body Inside Turn, Arch Turn Free Spin", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:swh", "KtjmkaNZoJ4", LibraryOfDance, 45, "salsa_swh_Sweetheart_Bounce", "Sweetheart Bounce", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:swb", "0J1iSLOlMyI", LibraryOfDance, 46, "salsa_swb_Sweetheart_Back_and_Forth", "Sweetheart (Back and Forth)", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:swm", "c12jYdoFGp8", LibraryOfDance, 47, "salsa_swm_Sweetheart_Back_and_Forth_with_Mixmaster", "Sweetheart (Back and Forth) with Mixmaster Exit", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:win", "Gg4yooxZz_A", LibraryOfDance, 48, "salsa_win_Windows", "Windows", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:wfl", "OV8ZrPuMsh4", LibraryOfDance, 49, "salsa_wfl_Windows_with_Face_Loop_Exit", "Windows with Face Loop Exit", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:mix", "XLA9EQOUfqs", LibraryOfDance, 50, "salsa_mix_Mixmaster", "Mixmaster", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:lfl", "81O2W4HIfvk", LibraryOfDance, 51, "salsa_lfl_Lead_s_Face_Loop", "Lead's Face Loop", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:ccp", "8LLRxClwTG0", LibraryOfDance, 52, "salsa_ccp_Cradle_Copa", "Cradle Copa", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:fcp", "-cRisjNnBCY", LibraryOfDance, 53, "salsa_fcp_Free_Copa", "Free Copa", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:shf", "4bddsE18SDw", LibraryOfDance, 54, "salsa_shf_Shoulder_Catch_Free_Spin", "Shoulder Catch, Free Spin", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:rcp", "LZjbOlLkXcw", LibraryOfDance, 55, "salsa_rcp_Rainbow_Copa", "Rainbow Copa", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:dcr", "4pTRyPW2h3w", LibraryOfDance, 56, "salsa_dcr_with_Reverse_Exit", "with Reverse Exit", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:whp", "uXD8OxbEF9M", LibraryOfDance, 57, "salsa_whp_Whip", "Whip", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cwp", "DyUyD3ARBug", LibraryOfDance, 58, "salsa_cwp_Cradle_Whip", "Cradle Whip", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:och", "Jp_26C-YKpc", LibraryOfDance, 59, "salsa_och_Ochos", "Ochos", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:ofs", "pjxu6j1-pDo", LibraryOfDance, 60, "salsa_ofs_Ochos_Follow_s_Solo", "Ochos (Follow's Solo)", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:occ", "xHjYuP3mtfU", LibraryOfDance, 61, "salsa_occ_Ochos_Counter_Crossing", "Ochos (Counter Crossing)", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cdp", "laoxsCe0J18", LibraryOfDance, 62, "salsa_cdp_Cross_Body_Lead_Dip", "Cross-Body Lead Dip", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:fsd", "v1BPe-LQA30", LibraryOfDance, 63, "salsa_fsd_Arch_Turn_Free_Spin_Dip", "Arch Turn Free Spin Dip", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:ffd", "bFC02bUpo-I", LibraryOfDance, 64, "salsa_ffd_Face_to_Face_Side_Dip", "Face-to-Face Side Dip", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:snr", "p9uvK6ZzgjA", LibraryOfDance, 65, "salsa_snr_Sombrero_Neck_Roll", "Sombrero Neck Roll", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:nrf", "adcE386zzeY", LibraryOfDance, 66, "salsa_nrf_Sombrero_Neck_Roll_Dip_to_Free_Spin", "Sombrero Neck Roll Dip to Free Spin", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:sbr", "MetJK7beeBY", LibraryOfDance, 67, "salsa_sbr_Side_Breaks", "Side Breaks", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:fwb", "2796Y79MSo4", LibraryOfDance, 68, "salsa_fwb_Fallaway_Breaks", "Fallaway Breaks", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:cbf", "uRCKrgMeYiM", LibraryOfDance, 69, "salsa_cbf_Crossover_Break_Spot_Turn_to_Fallaway_Br", "Crossover Break, Spot Turn to Fallaway Break", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:sch", "ZPFNTUx7KAE", LibraryOfDance, 70, "salsa_sch_The_Chase", "The Chase", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:sst", "w_1g7IDm6YQ", LibraryOfDance, 71, "salsa_sst_Spot_Turn", "Spot Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:srt", "ilRHHP6s3xI", LibraryOfDance, 72, "salsa_srt_Reverse_Spot_Turn", "Reverse Spot Turn", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:sct", "AcrLwBqE9jw", LibraryOfDance, 73, "salsa_sct_Cross_on_3_Turn_5_6_7", "Cross on 3, Turn 5-6-7", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:scf", "hMyeDx-RCvs", LibraryOfDance, 74, "salsa_scf_Cross_on_5_Turn_6_7", "Cross on 5, Turn 6-7", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:hmj", "B-15nLD1law", LibraryOfDance, 75, "salsa_hmj_Mirrored_J_Stroke", "Mirrored J-Stroke", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:hpj", "QhxdJjRlyKQ", LibraryOfDance, 76, "salsa_hpj_Parallel_J_Stroke", "Parallel J-Stroke", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:hcr", "tNugJcOiJk0", LibraryOfDance, 77, "salsa_hcr_Circular_Hands", "Circular Hands", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:lba", "khod6SpDp98", LibraryOfDance, 78, "salsa_lba_Basic", "Basic", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:lcs", "MOcuVMcUZj4", LibraryOfDance, 79, "salsa_lcs_Cross_Body_Transition", "Cross-Body Transition", None, 0.0),
    ExtraClipMeta("yt:library_of_dance_more:btb", "-vUSxvUI-FU", LibraryOfDance, 80, "salsa_btb_Behind_the_Back_Hand_Change", "Behind-the-Back Hand Change", None, 0.0),
  )

  private val byId: Map[String, ExtraClipMeta] = Catalog.map(m => m.id -> m).toMap

  def metaOf(id: String): Option[ExtraClipMeta] = byId.get(id)

  /** The extra clips whose PromptHMR GLB is finished (present in the PromptHMR training index), in catalog order
    * (Dance Dojo playlist order, then Library of Dance order). The clip loops its own YouTube video on the time range
    * the PromptHMR track covers: startSec..endSec from the index when known (Dance Dojo tracks start a few seconds into
    * the video, e.g. 2.50 s), otherwise from 0 to the GLB duration (at most the video duration).
    */
  def finishedClips(promptHmr: Map[String, TrainingMocapEntry]): Vector[YoutubeTrainingClip] =
    Catalog.flatMap { m =>
      promptHmr.get(m.id).map { e =>
        val end =
          if m.videoDurationSeconds > 0.0 then math.min(e.durationSeconds, m.videoDurationSeconds) else e.durationSeconds
        val (start, stop) = (e.startSec, e.endSec) match
          case (Some(a), Some(b)) if b > a =>
            val limit = if m.videoDurationSeconds > 0.0 then m.videoDurationSeconds else b
            (math.min(a, limit), math.min(b, limit))
          case _ => (0.0, end)
        YoutubeTrainingClip(m.id, m.videoId, m.author, m.index, m.stem, m.label, start, math.max(stop, start + 0.1), None)
      }
    }

  /** Registers the finished extra clips from a freshly loaded PromptHMR index; true when the registered set changed. */
  def registerFromIndex(promptHmr: Map[String, TrainingMocapEntry]): Boolean =
    YoutubeTrainingClips.registerExtraClips(finishedClips(promptHmr))
